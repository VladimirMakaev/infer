(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
module F = Format
module L = Logging

let procedures_schema prefix =
  (* [proc_uid] is meant to only be used with [Procname.to_unique_id]
     [Marshal]ed values must never be used as keys.
     A row with a CFG holds a definition. Its [definition_unit] is the translation unit it was
     captured from, and its [weak_definition] is 1 for a weak definition, 0 for a strong one and
     NULL when unknown ([ProcAttributes.definition_linkage]); both are NULL for a declaration. The
     linkage decides between two definitions of a procedure and the unit tells which definitions a
     new capture of that unit replaces ([DBWriterCommand]), which only SQL reads. *)
  Printf.sprintf
    {|
      CREATE TABLE IF NOT EXISTS %sprocedures
        ( proc_uid TEXT PRIMARY KEY NOT NULL
        , proc_attributes BLOB NOT NULL
        , cfg BLOB
        , callees BLOB NOT NULL
        , weak_definition INTEGER
        , definition_unit TEXT
        )
    |}
    prefix


let source_files_schema prefix =
  (* [Marshal]ed values must never be used as keys. [source_file] has a custom serialiser.
     [target_v2] holds a [Marshal]ed [TargetInfo.probe option]. It was [target], holding a
     [TargetInfo.t option]; renaming the column changes [schema_hum], so a results directory of
     an older build fails the format check (ResultsDir) instead of being read with the new type. A
     column whose [Marshal]ed type changes gets a new name.
     [capture_run] names the infer run that captured the file ([ResultsDir.RunState.current_run]):
     a file captured again by a later run replaces the definitions of its earlier capture. *)
  Printf.sprintf
    {|
      CREATE TABLE IF NOT EXISTS %ssource_files
        ( source_file TEXT PRIMARY KEY
        , type_environment BLOB NOT NULL
        , integer_type_widths BLOB
        , procedure_names BLOB NOT NULL
        , freshly_captured INT NOT NULL
        , textual TEXT
        , target_v2 BLOB
        , capture_run TEXT )
    |}
    prefix


let specs_schema prefix =
  (* [proc_uid] is meant to only be used with [Procname.to_unique_id]
     [Marshal]ed values must never be used as keys. *)
  Printf.sprintf
    {|
      CREATE TABLE IF NOT EXISTS %sspecs
        ( proc_uid TEXT PRIMARY KEY NOT NULL
        , proc_name BLOB NOT NULL
        , report_summary BLOB NOT NULL
        , summary_metadata BLOB
        , %s
        )
    |}
    prefix
    (F.asprintf "%a"
       (Pp.seq ~sep:", " (fun fmt payload_name -> F.fprintf fmt "%s BLOB" payload_name))
       PayloadId.database_fields )


let issues_schema prefix =
  Printf.sprintf
    {|
      CREATE TABLE IF NOT EXISTS %sissue_logs
        ( checker STRING NOT NULL
        , source_file TEXT NOT NULL
        , issue_log BLOB NOT NULL
        , PRIMARY KEY (checker, source_file)
        )
    |}
    prefix


(** The procedures table holds procedure descriptions written with [Marshal], which cannot tell that
    a value was written with another layout: reading one is undefined behaviour. Change this when
    the layout of a stored procedure description changes, so that a results directory captured
    before is rejected by the run-state check instead of being misread. Every capture database also
    stores it as its [user_version], so that merging a capture made with another layout is refused:
    a cached capture keeps no run state. *)
let cfg_format_version = 3

let check_attached_capture_format db ~db_name ~results_dir ~before =
  let log = Printf.sprintf "reading the capture format of '%s'" results_dir in
  let stmt = Sqlite3.prepare db (Printf.sprintf "PRAGMA %s.user_version" db_name) in
  match SqliteUtils.result_single_column_option db ~log stmt with
  | Some (Sqlite3.Data.INT n) when Int.equal (Int64.to_int_exn n) cfg_format_version ->
      ()
  | found ->
      L.die UserError
        "The capture in %s was written with procedure format %s, but this infer reads format %d; \
         capture it again with this infer before %s.@\n"
        results_dir
        (Option.value_map found ~default:"unknown" ~f:Sqlite3.Data.to_string_debug)
        cfg_format_version before


let check_attached_procedures_layout db ~db_name ~results_dir ~before =
  let columns db_name =
    let log = Printf.sprintf "reading the procedures columns of '%s'" db_name in
    let stmt = Sqlite3.prepare db (Printf.sprintf "PRAGMA %s.table_info(procedures)" db_name) in
    SqliteUtils.result_fold_rows db ~log stmt ~init:[] ~f:(fun columns stmt ->
        Sqlite3.column_text stmt 1 :: columns )
  in
  if not (List.equal String.equal (columns "main") (columns db_name)) then
    L.die UserError
      "The results in %s were written with another layout of procedures than this infer's; analyze \
       them again with this infer before %s.@\n"
      results_dir before


let schema_hum =
  String.concat ~sep:";\n"
    [procedures_schema ""; source_files_schema ""; specs_schema ""; issues_schema ""]


let create_procedures_table ~prefix db =
  SqliteUtils.exec db ~log:"creating procedures table" ~stmt:(procedures_schema prefix)


let create_source_files_table ~prefix db =
  SqliteUtils.exec db ~log:"creating source_files table" ~stmt:(source_files_schema prefix)


let create_specs_tables ~prefix db =
  SqliteUtils.exec db ~log:"creating specs table" ~stmt:(specs_schema prefix) ;
  SqliteUtils.exec db ~log:"creating issue logs table" ~stmt:(issues_schema prefix)


type id = CaptureDatabase | AnalysisDatabase [@@deriving show {with_path= false}]

let create_tables ?(prefix = "") db = function
  | CaptureDatabase ->
      create_procedures_table ~prefix db ;
      create_source_files_table ~prefix db
  | AnalysisDatabase ->
      create_procedures_table ~prefix db ;
      create_specs_tables ~prefix db


let get_db_entry = function
  | AnalysisDatabase ->
      ResultsDirEntryName.AnalysisDB
  | CaptureDatabase ->
      ResultsDirEntryName.CaptureDB


type location = Primary | Secondary of string [@@deriving show {with_path= false}, equal]

(** cannot use {!ResultsDir.get_path} due to circular dependency so re-implement it *)
let results_dir_get_path entry = ResultsDirEntryName.get_path ~results_dir:Config.results_dir entry

let get_db_path location id =
  match location with Secondary file -> file | Primary -> results_dir_get_path (get_db_entry id)


let do_in_db_dir db_path ~f =
  let dir = Filename.dirname db_path in
  let base_name = Filename.basename db_path in
  Utils.do_in_dir ~dir ~f:(fun () -> f base_name)


let create_db location id =
  let final_db_path = get_db_path location id in
  let pid = IUnix.getpid () in
  let temp_db_path =
    IFilename.temp_file ~in_dir:(results_dir_get_path Temporary)
      ( match id with
      | CaptureDatabase ->
          "capture." ^ Pid.to_string pid ^ ".db"
      | AnalysisDatabase ->
          "results." ^ Pid.to_string pid ^ ".db" )
      ".tmp"
  in
  let db = do_in_db_dir temp_db_path ~f:(fun db_path -> Sqlite3.db_open ~mutex:`FULL db_path) in
  SqliteUtils.exec db ~log:"sqlite page size"
    ~stmt:(Printf.sprintf "PRAGMA page_size=%d" Config.sqlite_page_size) ;
  create_tables db id ;
  ( match id with
  | CaptureDatabase ->
      SqliteUtils.exec db ~log:"capture format"
        ~stmt:(Printf.sprintf "PRAGMA user_version=%d" cfg_format_version)
  | AnalysisDatabase ->
      () ) ;
  (* This should be the default but better be sure, otherwise we cannot access the database concurrently. This has to happen before setting WAL mode. *)
  SqliteUtils.exec db ~log:"locking mode=NORMAL" ~stmt:"PRAGMA locking_mode=NORMAL" ;
  ( match Config.sqlite_vfs with
  | None ->
      (* Write-ahead log is much faster than other journalling modes. *)
      SqliteUtils.exec db ~log:"journal_mode=WAL" ~stmt:"PRAGMA journal_mode=WAL"
  | Some _ ->
      (* Can't use WAL with custom VFS *)
      () ) ;
  SqliteUtils.db_close db ;
  try Stdlib.Sys.rename temp_db_path final_db_path
  with Sys_error _ -> (* lost the race, doesn't matter *) ()


let make_callback_get_and_set () =
  let make_key () = DLS.new_key ~split_from_parent:Fn.id (fun () -> []) in
  let db_keys = [(AnalysisDatabase, make_key ()); (CaptureDatabase, make_key ())] in
  let get_db_callbacks id = Stdlib.List.assoc id db_keys |> DLS.get in
  let set_db_callbacks id callbacks = DLS.set (Stdlib.List.assoc id db_keys) callbacks in
  (get_db_callbacks, set_db_callbacks)


let get_new_db_callbacks, set_new_db_callbacks = make_callback_get_and_set ()

let on_new_database_connection id ~f =
  let callbacks = get_new_db_callbacks id in
  set_new_db_callbacks id (f :: callbacks)


let get_close_db_callbacks, set_close_db_callbacks = make_callback_get_and_set ()

let on_close_database id ~f =
  let callbacks = get_close_db_callbacks id in
  set_close_db_callbacks id (f :: callbacks)


type registered_stmt = unit -> Sqlite3.stmt * Sqlite3.db

let register_statement id =
  let k stmt0 =
    let stmt_key = DLS.new_key (fun () -> None) in
    let new_statement db =
      let stmt =
        try Sqlite3.prepare db stmt0
        with Sqlite3.Error error ->
          L.die InternalError "Could not prepare the following statement:@\n%s@\nReason: %s" stmt0
            error
      in
      on_close_database id ~f:(fun _ -> SqliteUtils.finalize db ~log:"db close callback" stmt) ;
      DLS.set stmt_key (Some (stmt, db))
    in
    on_new_database_connection id ~f:new_statement ;
    fun () ->
      match DLS.get stmt_key with
      | None ->
          L.(die InternalError) "database not initialized"
      | Some (stmt, db) ->
          (stmt, db)
  in
  fun stmt_fmt -> Printf.ksprintf k stmt_fmt


let with_registered_statement get_stmt ~f =
  PerfEvent.(log (fun logger -> log_begin_event logger ~name:"sql op" ())) ;
  let stmt, db = get_stmt () in
  let result = f db stmt in
  Sqlite3.reset stmt |> SqliteUtils.check_result_code db ~log:"reset prepared statement" ;
  Sqlite3.clear_bindings stmt
  |> SqliteUtils.check_result_code db ~log:"clear bindings of prepared statement" ;
  PerfEvent.(log (fun logger -> log_end_event logger ())) ;
  result


module UnsafeDatabaseRef : sig
  val get_database : id -> Sqlite3.db

  val db_close : unit -> unit

  val new_database_connection : location -> id -> unit

  val ensure_database_connection : location -> id -> unit

  val new_database_connections : location -> unit
end = struct
  let make_db_descr () =
    (* we implicitly throw away the descr of the parent domain here to avoid conflict *)
    let key = DLS.new_key (fun () -> None) in
    let get () = DLS.get key in
    let set descr = DLS.set key descr in
    (get, set)


  let get_db_descr, set_db_descr =
    let db_descr_xetters =
      [(CaptureDatabase, make_db_descr ()); (AnalysisDatabase, make_db_descr ())]
    in
    let get_db_descr id = (Stdlib.List.assoc id db_descr_xetters |> fst) () in
    let set_db_descr id descr = (Stdlib.List.assoc id db_descr_xetters |> snd) descr in
    (get_db_descr, set_db_descr)


  let get_database id =
    match get_db_descr id with
    | Some (_, db) ->
        db
    | None ->
        L.die InternalError
          "Could not open the database. Did you forget to call `ResultsDir.assert_results_dir \
           \"\"` or `ResultsDir.create_results_dir ()`?"


  let db_close_1 id =
    let descr = get_db_descr id in
    Option.iter descr ~f:(fun (loc, db) ->
        L.debug Capture Verbose "Closing an existing database connection %a %a@\n" pp_location loc
          pp_id id ;
        let callbacks = get_close_db_callbacks id in
        List.iter ~f:(fun callback -> callback db) callbacks ;
        set_close_db_callbacks id [] ;
        SqliteUtils.db_close db ;
        set_db_descr id None )


  let db_close () = List.iter [CaptureDatabase; AnalysisDatabase] ~f:db_close_1

  let new_database_connection location id =
    L.debug Capture Verbose "Opening a new database connection %a %a@\n" pp_location location pp_id
      id ;
    (* we always want at most one connection alive throughout the lifetime of the module *)
    db_close_1 id ;
    let db_path = get_db_path location id in
    let db =
      do_in_db_dir db_path ~f:(fun db_path ->
          let mutex = if Config.multicore then `NO else `FULL in
          Sqlite3.db_open ~mode:`NO_CREATE ~cache:`PRIVATE ~mutex ?vfs:Config.sqlite_vfs ~uri:true
            db_path )
    in
    Sqlite3.busy_timeout db Config.sqlite_lock_timeout ;
    SqliteUtils.exec db ~log:"mmap"
      ~stmt:(Printf.sprintf "PRAGMA mmap_size=%d" Config.sqlite_mmap_size) ;
    SqliteUtils.exec db ~log:"synchronous=OFF" ~stmt:"PRAGMA synchronous=OFF" ;
    SqliteUtils.exec db ~log:"sqlite cache size"
      ~stmt:(Printf.sprintf "PRAGMA cache_size=%i" Config.sqlite_cache_size) ;
    set_db_descr id (Some (location, db)) ;
    List.iter ~f:(fun callback -> callback db) (get_new_db_callbacks id)


  let ensure_database_connection location id =
    match get_db_descr id with
    | Some (actual_location, _) when equal_location actual_location location ->
        ()
    | _ ->
        new_database_connection location id


  let new_database_connections location =
    List.iter ~f:(new_database_connection location) [CaptureDatabase; AnalysisDatabase]
end

include UnsafeDatabaseRef

let () = Epilogues.register ~f:db_close ~description:"closing database connection"

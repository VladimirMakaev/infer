(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
module L = Logging
module F = Format

let store_sql_time = ref ExecutionDuration.zero

(** Capturing into the results of an earlier run, that is in a run that cleared the freshness of
    every file while procedures were stored: [written] holds the procedures whose row this run
    wrote, and [deferred] the best definition of a procedure this run captured that lost to a row
    which the earlier run stored in a file this run has not captured again yet, with that file. A
    fresh capture has neither table and keeps the plain tie-break of [replace_attributes]. *)
module Recapture = struct
  let written = "recapture_written_procedures"

  let deferred = "recapture_deferred_procedures"

  (* whether the tables exist, per process, until the database is closed *)
  let active = ref None

  (* the statements on the tables, prepared once they are known to exist *)
  let statements = Hashtbl.create (module String)

  let statement db sql =
    if Hashtbl.is_empty statements then
      Database.on_close_database CaptureDatabase ~f:(fun db ->
          Hashtbl.iter statements ~f:(fun stmt -> SqliteUtils.finalize db ~log:"recapture" stmt) ;
          Hashtbl.clear statements ;
          active := None ) ;
    Hashtbl.find_or_add statements sql ~default:(fun () -> Sqlite3.prepare db sql)


  (* run [sql] with [args] bound in order, [f] folding the rows *)
  let query db ~log sql args ~f =
    let stmt = statement db sql in
    List.iteri args ~f:(fun i arg ->
        Sqlite3.bind stmt (i + 1) arg |> SqliteUtils.check_result_code db ~log:(log ^ " bind") ) ;
    let rows = SqliteUtils.result_fold_rows ~finalize:false db ~log stmt ~init:[] ~f in
    Sqlite3.reset stmt |> SqliteUtils.check_result_code db ~log:(log ^ " reset") ;
    Sqlite3.clear_bindings stmt |> SqliteUtils.check_result_code db ~log:(log ^ " clear") ;
    rows


  let exists db ~log sql args =
    not (List.is_empty (query db ~log sql args ~f:(fun acc _ -> () :: acc)))


  let exec db ~log sql args = ignore (query db ~log sql args ~f:(fun acc _ -> acc))

  let is_active db =
    match !active with
    | Some is_active ->
        is_active
    | None ->
        let is_active =
          exists db ~log:"recapture tables"
            "SELECT 1 FROM sqlite_master WHERE type = 'table' AND name = ?1"
            [Sqlite3.Data.TEXT written]
        in
        active := Some is_active ;
        is_active


  (** At the start of a run that marks every file stale: a run capturing again into stored
      procedures starts with empty tables, any other one drops them. *)
  let start_run db =
    let recapture = exists db ~log:"stored procedures" "SELECT 1 FROM procedures LIMIT 1" [] in
    let exec_ddl stmt = SqliteUtils.exec db ~log:"recapture tables" ~stmt in
    if recapture then (
      exec_ddl
        (Printf.sprintf "CREATE TABLE IF NOT EXISTS %s (proc_uid TEXT PRIMARY KEY NOT NULL)" written) ;
      exec_ddl
        (Printf.sprintf
           "CREATE TABLE IF NOT EXISTS %s (proc_uid TEXT PRIMARY KEY NOT NULL, proc_attributes \
            BLOB NOT NULL, cfg BLOB, callees BLOB NOT NULL, blocked_by NOT NULL)"
           deferred ) ;
      exec_ddl ("DELETE FROM " ^ written) ;
      exec_ddl ("DELETE FROM " ^ deferred) )
    else (
      exec_ddl ("DROP TABLE IF EXISTS " ^ written) ;
      exec_ddl ("DROP TABLE IF EXISTS " ^ deferred) ) ;
    active := Some recapture


  type row =
    {uid: Sqlite3.Data.t; attributes: Sqlite3.Data.t; cfg: Sqlite3.Data.t; callees: Sqlite3.Data.t}

  let has_cfg = function Sqlite3.Data.NULL -> false | _ -> true

  let text = function Sqlite3.Data.BLOB s | Sqlite3.Data.TEXT s -> s | _ -> ""

  (* the tie-break of [replace_attributes]: whether [kept] stays against [other] *)
  let keeps ~kept ~other =
    (has_cfg kept.cfg && not (has_cfg other.cfg))
    || Bool.equal (has_cfg kept.cfg) (has_cfg other.cfg)
       && String.(text other.attributes < text kept.attributes)


  let record db uid =
    exec db ~log:"recapture record" ("INSERT OR IGNORE INTO " ^ written ^ " VALUES (?1)") [uid]


  let replace db row =
    exec db ~log:"recapture replace" "INSERT OR REPLACE INTO procedures VALUES (?1, ?2, ?3, ?4)"
      [row.uid; row.attributes; row.cfg; row.callees] ;
    record db row.uid


  (* the plain tie-break, against a row of this run *)
  let compete db row =
    exec db ~log:"recapture compete"
      {|INSERT OR REPLACE INTO procedures SELECT ?1, ?2, ?3, ?4 WHERE NOT EXISTS
        (SELECT 1 FROM procedures WHERE proc_uid = ?1 AND ((?3 IS NOT NULL) < (cfg IS NOT NULL)
         OR ((?3 IS NOT NULL) = (cfg IS NOT NULL) AND ?2 < proc_attributes)))|}
      [row.uid; row.attributes; row.cfg; row.callees] ;
    if Sqlite3.changes db > 0 then record db row.uid


  let deferred_row db uid =
    query db ~log:"recapture deferred"
      ("SELECT proc_attributes, cfg, callees FROM " ^ deferred ^ " WHERE proc_uid = ?1")
      [uid]
      ~f:(fun acc stmt ->
        { uid
        ; attributes= Sqlite3.column stmt 0
        ; cfg= Sqlite3.column stmt 1
        ; callees= Sqlite3.column stmt 2 }
        :: acc )
    |> List.hd


  let undefer db uid =
    exec db ~log:"recapture undefer" ("DELETE FROM " ^ deferred ^ " WHERE proc_uid = ?1") [uid]


  let defer db row ~blocked_by =
    exec db ~log:"recapture defer"
      ("INSERT OR REPLACE INTO " ^ deferred ^ " VALUES (?1, ?2, ?3, ?4, ?5)")
      [row.uid; row.attributes; row.cfg; row.callees; blocked_by]


  (** Store [row], captured in [stored.source_file], in a run capturing again into stored
      procedures. *)
  let replace_attributes db (stored : DBWriterS.stored_inspector option) row =
    let current =
      query db ~log:"recapture stored"
        ( "SELECT p.proc_attributes, p.cfg, w.proc_uid IS NOT NULL FROM procedures AS p LEFT JOIN "
        ^ written ^ " AS w ON w.proc_uid = p.proc_uid WHERE p.proc_uid = ?1" )
        [row.uid]
        ~f:(fun acc stmt ->
          let old = {row with attributes= Sqlite3.column stmt 0; cfg= Sqlite3.column stmt 1} in
          ( old
          , match Sqlite3.column stmt 2 with
            | Sqlite3.Data.INT n ->
                not (Int64.equal n Int64.zero)
            | _ ->
                false )
          :: acc )
      |> List.hd
    in
    (* decodes the stored row once: runs the check on a definition and returns its own file *)
    let inspect old ~owner_needed =
      Option.bind stored ~f:(fun {DBWriterS.inspect; check_definition; _} ->
          let defined = check_definition && has_cfg old.cfg in
          if owner_needed || defined then inspect old.attributes ~defined else None )
    in
    match current with
    | None ->
        replace db row
    | Some (old, true) ->
        (* this run's row: the plain tie-break *)
        ignore (inspect old ~owner_needed:false) ;
        compete db row
    | Some (old, false) -> (
        (* the earlier run's row, and this run's best definition so far *)
        let best =
          match deferred_row db row.uid with
          | Some other when keeps ~kept:other ~other:row ->
              other
          | _ ->
              row
        in
        match (inspect old ~owner_needed:true, stored) with
        | Some owner, Some {DBWriterS.source_file; _}
          when String.equal (text owner) (text source_file)
               || exists db ~log:"recapture fresh"
                    "SELECT 1 FROM source_files WHERE source_file = ?1 AND freshly_captured = 1"
                    [owner] ->
            (* stored by the earlier capture of a file that this run captures again: retired *)
            replace db best ;
            undefer db row.uid
        | Some owner, _ when keeps ~kept:old ~other:best ->
            (* stored in a file that this run may still capture again *)
            defer db best ~blocked_by:owner
        | Some _, _ ->
            replace db best ;
            undefer db row.uid
        | None, _ ->
            (* located in another file, eg a header that other files define it in too *)
            compete db row )


  (** [source_file] starts being captured in this run: the definitions deferred behind the rows its
      earlier capture stored take their place, or compete with the rows of this run. *)
  let promote db ~source_file =
    let blocked =
      query db ~log:"recapture blocked"
        ( "SELECT proc_uid, proc_attributes, cfg, callees FROM " ^ deferred
        ^ " WHERE blocked_by = ?1" )
        [source_file]
        ~f:(fun acc stmt ->
          { uid= Sqlite3.column stmt 0
          ; attributes= Sqlite3.column stmt 1
          ; cfg= Sqlite3.column stmt 2
          ; callees= Sqlite3.column stmt 3 }
          :: acc )
    in
    if not (List.is_empty blocked) then (
      exec db ~log:"recapture unblock"
        ("DELETE FROM " ^ deferred ^ " WHERE blocked_by = ?1")
        [source_file] ;
      List.iter blocked ~f:(fun row ->
          if
            exists db ~log:"recapture written"
              ("SELECT 1 FROM " ^ written ^ " WHERE proc_uid = ?1")
              [row.uid]
          then compete db row
          else replace db row ) )
end

module Implementation : DBWriterS.S = struct
  let add_source_file =
    let source_file_store_statement =
      Database.register_statement CaptureDatabase
        {|
          INSERT OR REPLACE INTO source_files
          VALUES (:source, :tenv, :integer_type_widths, :proc_names, :freshly_captured, :textual, :target)
        |}
    in
    let store ~source_file ~tenv ~integer_type_widths ~proc_names ~textual ~target =
      Database.with_registered_statement source_file_store_statement ~f:(fun db store_stmt ->
          Sqlite3.bind store_stmt 1 source_file
          (* :source *)
          |> SqliteUtils.check_result_code db ~log:"store bind source file" ;
          Sqlite3.bind store_stmt 2 tenv
          (* :tenv *)
          |> SqliteUtils.check_result_code db ~log:"store bind type environment" ;
          Sqlite3.bind store_stmt 3 integer_type_widths
          (* :integer_type_widths *)
          |> SqliteUtils.check_result_code db ~log:"store bind integer type widths" ;
          Sqlite3.bind store_stmt 4 proc_names
          (* :proc_names *)
          |> SqliteUtils.check_result_code db ~log:"store bind proc names" ;
          Sqlite3.bind store_stmt 5 (Sqlite3.Data.INT Int64.one)
          (* :freshly_captured *)
          |> SqliteUtils.check_result_code db ~log:"store freshness" ;
          Sqlite3.bind store_stmt 6 textual
          (* :textual *)
          |> SqliteUtils.check_result_code db ~log:"store bind textual" ;
          Sqlite3.bind store_stmt 7 target
          (* :target *)
          |> SqliteUtils.check_result_code db ~log:"store bind target" ;
          SqliteUtils.result_unit ~finalize:false ~log:"Cfg.store" db store_stmt )
    in
    fun ~source_file ~tenv ~integer_type_widths ~proc_names ~textual ~target ->
      let db = Database.get_database CaptureDatabase in
      if Recapture.is_active db then
        SqliteUtils.transaction ~immediate:true db ~f:(fun () ->
            Recapture.promote db ~source_file ;
            store ~source_file ~tenv ~integer_type_widths ~proc_names ~textual ~target )
      else store ~source_file ~tenv ~integer_type_widths ~proc_names ~textual ~target


  let canonicalize () =
    Database.get_database CaptureDatabase
    |> SqliteUtils.exec ~log:"checkpointing" ~stmt:"PRAGMA wal_checkpoint(TRUNCATE)"


  let delete_all_specs () =
    let db = Database.get_database AnalysisDatabase in
    SqliteUtils.exec ~log:"drop specs table" ~stmt:"DELETE FROM specs" db ;
    SqliteUtils.exec ~log:"drop issue_logs table" ~stmt:"DELETE FROM issue_logs" db


  let delete_attributes =
    let delete_statement =
      Database.register_statement CaptureDatabase "DELETE FROM procedures WHERE proc_uid = :k"
    in
    fun ~proc_uid ->
      Database.with_registered_statement delete_statement ~f:(fun db delete_stmt ->
          Sqlite3.bind delete_stmt 1 (Sqlite3.Data.TEXT proc_uid)
          |> SqliteUtils.check_result_code db ~log:"delete attrs bind proc_uid" ;
          SqliteUtils.result_unit ~finalize:false ~log:"delete attrs" db delete_stmt )


  let delete_issue_logs =
    let delete_statement =
      Database.register_statement AnalysisDatabase "DELETE FROM issue_logs WHERE source_file = :k"
    in
    fun ~source_file ->
      Database.with_registered_statement delete_statement ~f:(fun db delete_stmt ->
          Sqlite3.bind delete_stmt 1 source_file
          |> SqliteUtils.check_result_code db ~log:"delete issue_logs bind source_file" ;
          SqliteUtils.result_unit ~finalize:false ~log:"delete issue_logs" db delete_stmt )


  let delete_specs =
    let delete_statement =
      Database.register_statement AnalysisDatabase "DELETE FROM specs WHERE proc_uid = :k"
    in
    let delete_spec ~proc_uid =
      Database.with_registered_statement delete_statement ~f:(fun db delete_stmt ->
          Sqlite3.bind delete_stmt 1 (Sqlite3.Data.TEXT proc_uid)
          |> SqliteUtils.check_result_code db ~log:"delete spec bind proc_uid" ;
          SqliteUtils.result_unit ~finalize:false ~log:"delete spec" db delete_stmt )
    in
    fun ~proc_uids ->
      SqliteUtils.transaction (Database.get_database AnalysisDatabase) ~f:(fun () ->
          List.iter proc_uids ~f:(fun proc_uid -> delete_spec ~proc_uid) )


  let mark_all_source_files_stale () =
    let db = Database.get_database CaptureDatabase in
    SqliteUtils.exec db ~stmt:"UPDATE source_files SET freshly_captured = 0" ~log:"mark_all_stale" ;
    Recapture.start_run db


  let merge_procedures_table ~db ~to_db ~db_file =
    (* Do the merge purely in SQL for great speed. The query works by doing a left join between the
       sub-table and the main one, and applying the same "more defined" logic as in [replace_attributes] in the
       cases where a proc_name is present in both the sub-table and the main one (main.proc_uid !=
       NULL). All the rows that pass this filter are inserted/updated into the main table. *)
    Database.get_database db
    |> SqliteUtils.exec
         ~log:(Printf.sprintf "copying procedures of database '%s'" db_file)
         ~stmt:
           (Printf.sprintf
              {|
                INSERT OR REPLACE INTO %s.procedures
                SELECT
                  sub.proc_uid,
                  sub.proc_attributes,
                  sub.cfg,
                  sub.callees
                FROM (
                  attached.procedures AS sub
                  LEFT OUTER JOIN %s.procedures AS main
                  ON sub.proc_uid = main.proc_uid )
                WHERE
                  main.proc_uid IS NULL
                  OR
                  (main.cfg IS NOT NULL) < (sub.cfg IS NOT NULL)
                  OR
                  ((main.cfg IS NULL) = (sub.cfg IS NULL) AND main.proc_attributes < sub.proc_attributes)
              |}
              to_db to_db )


  let merge_captures ~root ~infer_deps_file =
    let merge_source_files_table ~db_file =
      Database.get_database CaptureDatabase
      |> SqliteUtils.exec
           ~log:(Printf.sprintf "copying source_files of database '%s'" db_file)
           ~stmt:
             {|
              INSERT OR REPLACE INTO memdb.source_files
              SELECT source_file, type_environment, integer_type_widths, procedure_names, 1, textual, target
              FROM attached.source_files
            |}
    in
    (* A capture whose process died partway can hold procedures while never having recorded the
       file they belong to. Taking its procedures would give the analysis one whose type
       environment it cannot find, which is fatal and costs every other file in the merge its
       results, so leave such a capture out and say so. *)
    let records_no_source_file ~db_file =
      let db = Database.get_database CaptureDatabase in
      let count table =
        let log = Printf.sprintf "counting %s of database '%s'" table db_file in
        let stmt = Sqlite3.prepare db (Printf.sprintf "SELECT count(*) FROM attached.%s" table) in
        match SqliteUtils.result_single_column_option db ~log stmt with
        | Some (Sqlite3.Data.INT n) ->
            Int64.to_int_exn n
        | _ ->
            0
      in
      Int.equal (count "source_files") 0 && count "procedures" > 0
    in
    let merge_db infer_out_src =
      let db_file = ResultsDirEntryName.get_path ~results_dir:infer_out_src CaptureDB in
      if not (ISys.file_exists db_file) then
        L.die InternalError "Tried to merge in DB at %s but path does not exist.@\n" db_file ;
      let main_db = Database.get_database CaptureDatabase in
      SqliteUtils.with_attached_db main_db ~db_file ~db_name:"attached" ~f:(fun () ->
          if records_no_source_file ~db_file then
            L.user_error
              "The capture in %s holds procedures but records no source file, so its capture did \
               not finish; leaving it out of the merge. The files it should have covered have no \
               results.@\n"
              infer_out_src
          else (
            merge_procedures_table ~db:CaptureDatabase ~to_db:"memdb" ~db_file ;
            merge_source_files_table ~db_file ) )
    in
    let copy_to_main db =
      SqliteUtils.exec db ~log:"Copying procedures into main db"
        ~stmt:"INSERT OR REPLACE INTO procedures SELECT * FROM memdb.procedures" ;
      SqliteUtils.exec db ~log:"Copying source_files into main db"
        ~stmt:"INSERT OR REPLACE INTO source_files SELECT * FROM memdb.source_files"
    in
    let main_db = Database.get_database CaptureDatabase in
    SqliteUtils.with_attached_db main_db ~db_file:":memory:" ~db_name:"memdb" ~f:(fun () ->
        Database.create_tables ~prefix:"memdb." main_db CaptureDatabase ;
        Utils.iter_infer_deps infer_deps_file ~root ~f:merge_db ;
        copy_to_main main_db )


  let merge_summaries ~infer_outs =
    let merge_specs_table ~db_file =
      Database.get_database AnalysisDatabase
      |> SqliteUtils.exec
           ~log:(Printf.sprintf "copying specs of database '%s'" db_file)
           ~stmt:
             (Printf.sprintf
                {|
                  INSERT OR REPLACE INTO specs
                  SELECT
                    sub.proc_uid,
                    sub.proc_name,
                    sub.report_summary,
                    sub.summary_metadata,
                    %s
                  FROM (
                    attached.specs AS sub
                    LEFT OUTER JOIN specs AS main
                    ON sub.proc_uid = main.proc_uid )
                  WHERE
                    main.proc_uid IS NULL
                  OR
                    main.report_summary >= sub.report_summary
                |}
                ( PayloadId.database_fields
                |> List.map ~f:(fun s -> "sub." ^ s)
                |> String.concat ~sep:", " ) )
    in
    let merge_issues_table ~db_file =
      Database.get_database AnalysisDatabase
      |> SqliteUtils.exec
           ~log:(Printf.sprintf "copying issues of database '%s'" db_file)
           ~stmt:
             {|
                INSERT OR REPLACE INTO issue_logs
                SELECT
                  sub.checker,
                  sub.source_file,
                  sub.issue_log
                FROM (
                  attached.issue_logs AS sub
                  LEFT OUTER JOIN issue_logs AS main
                  ON (sub.checker = main.checker AND sub.source_file = main.source_file) )
                WHERE
                  main.checker IS NULL
                OR
                  main.source_file IS NULL
                OR
                  main.issue_log >= sub.issue_log
              |}
    in
    let main_db = Database.get_database AnalysisDatabase in
    List.iter infer_outs ~f:(fun results_dir ->
        let db_file = ResultsDirEntryName.get_path ~results_dir AnalysisDB in
        SqliteUtils.with_attached_db main_db ~db_file ~db_name:"attached" ~f:(fun () ->
            merge_procedures_table ~db:AnalysisDatabase ~to_db:"main" ~db_file ;
            merge_specs_table ~db_file ;
            merge_issues_table ~db_file ) )


  let replace_attributes =
    let do_attribute_replace_statement db =
      (* The innermost SELECT returns 1 iff there is a row with the same procedure uid but which is strictly
         more defined than the one we are trying to store. This is either because the stored proc has a CFG
         and ours doesn't, or because the procedures are equally (un)defined but the attributes of the stored
         one are lexicographically smaller. The latter is used purely to impose determinism.

         The outermost operation will insert or replace the given values only if the innermost query returns
         nothing. *)
      (* TRICK: older versions of sqlite (prior to version 3.15.0 (2016-10-14)) do not support row
         values so the lexicographic ordering for (:cgf, :proc_attributes) is done by hand *)
      Database.register_statement db
        {|
          INSERT OR REPLACE INTO procedures
          SELECT :uid, :pattr, :cfg, :callees
          WHERE NOT EXISTS
          (
            SELECT 1
            FROM procedures
            WHERE proc_uid = :uid
            AND (
                  (:cfg IS NOT NULL) < (cfg IS NOT NULL)
                  OR
                  ((:cfg IS NOT NULL) = (cfg IS NOT NULL) AND :pattr < proc_attributes)
            )
          )
        |}
    in
    let attribute_replace_statement_adb = do_attribute_replace_statement AnalysisDatabase in
    let attribute_replace_statement_cdb = do_attribute_replace_statement CaptureDatabase in
    let select_definition_statement db =
      Database.register_statement db
        "SELECT proc_attributes FROM procedures WHERE proc_uid = :k AND cfg IS NOT NULL"
    in
    let select_definition_statement_adb = select_definition_statement AnalysisDatabase in
    let select_definition_statement_cdb = select_definition_statement CaptureDatabase in
    fun ~stored ~proc_uid ~proc_attributes ~cfg ~callees ~analysis ->
      let recapture_db =
        if analysis then None
        else
          let db = Database.get_database CaptureDatabase in
          Option.some_if (Recapture.is_active db) db
      in
      match recapture_db with
      | Some db ->
          SqliteUtils.transaction ~immediate:true db ~f:(fun () ->
              Recapture.replace_attributes db stored
                {uid= Sqlite3.Data.TEXT proc_uid; attributes= proc_attributes; cfg; callees} )
      | None ->
          Option.iter stored ~f:(fun {DBWriterS.check_definition; inspect; _} ->
              if check_definition then
                let stmt =
                  if analysis then select_definition_statement_adb
                  else select_definition_statement_cdb
                in
                Database.with_registered_statement stmt ~f:(fun db select_stmt ->
                    Sqlite3.bind select_stmt 1 (Sqlite3.Data.TEXT proc_uid)
                    |> SqliteUtils.check_result_code db ~log:"select definition bind proc_uid" ;
                    SqliteUtils.result_single_column_option ~finalize:false ~log:"select definition"
                      db select_stmt )
                |> Option.iter ~f:(fun attributes -> ignore (inspect attributes ~defined:true)) ) ;
          let run_query stmt =
            Database.with_registered_statement stmt ~f:(fun db replace_stmt ->
                Sqlite3.bind replace_stmt 1 (* :proc_uid *) (Sqlite3.Data.TEXT proc_uid)
                |> SqliteUtils.check_result_code db ~log:"replace bind proc_uid" ;
                Sqlite3.bind replace_stmt 2 (* :pattr *) proc_attributes
                |> SqliteUtils.check_result_code db ~log:"replace bind proc proc_attributes" ;
                Sqlite3.bind replace_stmt 3 (* :cfg *) cfg
                |> SqliteUtils.check_result_code db ~log:"replace bind cfg" ;
                Sqlite3.bind replace_stmt 4 (* :callees *) callees
                |> SqliteUtils.check_result_code db ~log:"replace bind callees" ;
                SqliteUtils.result_unit db ~finalize:false ~log:"replace_attributes" replace_stmt )
          in
          if analysis then run_query attribute_replace_statement_adb
          else run_query attribute_replace_statement_cdb


  (** drop everything except reports *)
  let shrink_analysis_db () =
    let db = Database.get_database AnalysisDatabase in
    SqliteUtils.exec db ~log:"nullify analysis summaries"
      ~stmt:
        (Printf.sprintf "UPDATE specs SET summary_metadata=NULL, %s"
           (F.asprintf "%a"
              (Pp.seq ~sep:", " (fun fmt payload_name -> F.fprintf fmt "%s=NULL" payload_name))
              PayloadId.database_fields ) ) ;
    SqliteUtils.exec db ~log:"vacuum analysis database" ~stmt:"VACUUM" ;
    SqliteUtils.exec db ~log:"checkpointing" ~stmt:"PRAGMA wal_checkpoint(TRUNCATE)"


  let store_issue_log =
    let store_statement =
      Database.register_statement AnalysisDatabase
        {|
          INSERT OR REPLACE INTO issue_logs
          VALUES (:checker, :source_file, :issue_log)
        |}
    in
    fun ~checker ~source_file ~issue_log ->
      Database.with_registered_statement store_statement ~f:(fun db store_stmt ->
          Sqlite3.bind store_stmt 1 (Sqlite3.Data.TEXT checker)
          |> SqliteUtils.check_result_code db ~log:"store issuelog bind checker" ;
          Sqlite3.bind store_stmt 2 source_file
          |> SqliteUtils.check_result_code db ~log:"store issuelog bind source_file" ;
          Sqlite3.bind store_stmt 3 issue_log
          |> SqliteUtils.check_result_code db ~log:"store issuelog bind issue_log" ;
          SqliteUtils.result_unit ~finalize:false ~log:"store issuelog" db store_stmt )


  let specs_overwrite_counts =
    (* We don't want to keep all [proc_uid]s in memory just to keep an overwrite count,
       so use a table keyed on their integer hashes; collisions will just lead to some noise. *)
    IInt.Hash.create 10


  let select_report_summary =
    let select_statement =
      Database.register_statement AnalysisDatabase
        "SELECT report_summary FROM specs WHERE proc_uid = :proc_uid"
    in
    fun ~proc_uid ->
      Database.with_registered_statement select_statement ~f:(fun db select_stmt ->
          Sqlite3.bind_name select_stmt ":proc_uid" (TEXT proc_uid)
          |> SqliteUtils.check_result_code db ~log:"select report summary proc_uid" ;
          SqliteUtils.result_option ~finalize:false ~log:"select report summary"
            ~read_row:(fun stmt -> Sqlite3.column stmt 0)
            db select_stmt )


  let select_pulse_spec =
    let select_statement =
      Database.register_statement AnalysisDatabase
        {|
          SELECT report_summary, summary_metadata, %s FROM specs
          WHERE proc_uid = :proc_uid
        |}
        PayloadId.Variants.pulse.Variant.name
    in
    fun ~proc_uid ->
      Database.with_registered_statement select_statement ~f:(fun db select_stmt ->
          Sqlite3.bind_name select_stmt ":proc_uid" (TEXT proc_uid)
          |> SqliteUtils.check_result_code db ~log:"select pulse spec proc_uid" ;
          SqliteUtils.result_option ~finalize:false ~log:"select pulse spec"
            ~read_row:(fun stmt ->
              let report_summary = Sqlite3.column stmt 0 in
              let summary_metadata = Sqlite3.column stmt 1 in
              let pulse_payload = Sqlite3.column stmt 2 in
              (report_summary, summary_metadata, pulse_payload) )
            db select_stmt )


  let start () = ()

  let store_spec =
    let insert_or_replace_statement =
      Database.register_statement AnalysisDatabase
        {|
          INSERT OR REPLACE INTO specs
          VALUES (:proc_uid, :proc_name, :report_summary, :summary_metadata, %s)
        |}
        (F.asprintf "%a"
           (Pp.seq ~sep:", " (fun fmt payload_name -> F.fprintf fmt ":%s" payload_name))
           PayloadId.database_fields )
    in
    let update_statement =
      let stmts =
        List.fold PayloadId.database_fields ~init:IString.Map.empty ~f:(fun acc payload_id ->
            IString.Map.add payload_id
              (Database.register_statement AnalysisDatabase
                 {|
                     UPDATE specs SET
                       report_summary = :report_summary,
                       summary_metadata = :summary_metadata,
                       %s = :value
                     WHERE proc_uid = :proc_uid
                   |}
                 payload_id )
              acc )
      in
      fun payload_id -> IString.Map.find (PayloadId.Variants.to_name payload_id) stmts
    in
    fun ?(transaction = false)
      analysis_req
      ~proc_uid
      ~proc_name
      ~merge_pulse_payload
      ~merge_report_summary
      ~merge_summary_metadata
    ->
      let proc_uid_hash = String.hash proc_uid in
      IInt.Hash.find_opt specs_overwrite_counts proc_uid_hash
      |> Option.value_map ~default:0 ~f:(( + ) 1)
      (* [default] is 0 as we are only counting overwrites *)
      |> IInt.Hash.replace specs_overwrite_counts proc_uid_hash ;
      let now = ExecutionDuration.counter () in
      let f () =
        let found_old, old_report_summary, old_summary_metadata, old_pulse_payload =
          match select_pulse_spec ~proc_uid with
          | Some (report_summary, summary_metadata, pulse_payload) ->
              (true, Some report_summary, Some summary_metadata, Some pulse_payload)
          | None ->
              (false, None, None, None)
        in
        let report_summary = merge_report_summary ~old_report_summary in
        let summary_metadata = merge_summary_metadata ~old_summary_metadata in
        let payloads = merge_pulse_payload ~old_pulse_payload in
        let stmt, binds =
          match (analysis_req : AnalysisRequest.t) with
          | One payload_id when found_old ->
              ( update_statement payload_id
              , [ report_summary
                ; summary_metadata
                ; List.nth_exn payloads (PayloadId.Variants.to_rank payload_id)
                ; Sqlite3.Data.TEXT proc_uid ] )
          | One _ | All | CheckerWithoutPayload _ ->
              ( insert_or_replace_statement
              , Sqlite3.Data.TEXT proc_uid :: proc_name :: report_summary :: summary_metadata
                :: payloads )
        in
        Database.with_registered_statement stmt ~f:(fun db store_stmt ->
            Sqlite3.bind_values store_stmt binds
            |> SqliteUtils.check_result_code db ~log:"store spec bind_values" ;
            SqliteUtils.result_unit ~finalize:false ~log:"store spec" db store_stmt )
      in
      if transaction then
        SqliteUtils.transaction ~immediate:true (Database.get_database AnalysisDatabase) ~f
      else f () ;
      store_sql_time := ExecutionDuration.add_duration_since !store_sql_time now


  let terminate () =
    let overwrites = IInt.Hash.fold (fun _hash count acc -> acc + count) specs_overwrite_counts 0 in
    StatsLogging.log_count ~label:"overwritten_specs" ~value:overwrites ;
    L.debug Analysis Quiet "Detected %d spec overwrites.@\n" overwrites


  let update_report_summary =
    let store_statement =
      Database.register_statement AnalysisDatabase
        "UPDATE specs SET report_summary = :report_summary WHERE proc_uid = :proc_uid"
    in
    fun ?(transaction = false) ~proc_uid ~merge_report_summary () ->
      let now = ExecutionDuration.counter () in
      let f () =
        let old_report_summary = select_report_summary ~proc_uid in
        let report_summary = merge_report_summary ~old_report_summary in
        Database.with_registered_statement store_statement ~f:(fun db store_stmt ->
            Sqlite3.bind_values store_stmt [report_summary; Sqlite3.Data.TEXT proc_uid]
            |> SqliteUtils.check_result_code db ~log:"store report summary bind_values" ;
            SqliteUtils.result_unit ~finalize:false ~log:"store report summary" db store_stmt )
      in
      if transaction then
        SqliteUtils.transaction ~immediate:true (Database.get_database AnalysisDatabase) ~f
      else f () ;
      store_sql_time := ExecutionDuration.add_duration_since !store_sql_time now
end

type t =
  | AddSourceFile of
      { source_file: Sqlite3.Data.t
      ; tenv: Sqlite3.Data.t
      ; integer_type_widths: Sqlite3.Data.t
      ; proc_names: Sqlite3.Data.t
      ; textual: Sqlite3.Data.t
      ; target: Sqlite3.Data.t }
  | Checkpoint
  | DeleteAllSpecs
  | DeleteAttributes of {proc_uid: string}
  | DeleteIssueLogs of {source_file: Sqlite3.Data.t}
  | DeleteSpecs of {proc_uids: string list}
  | MarkAllSourceFilesStale
  | MergeCaptures of {root: string; infer_deps_file: string}
  | MergeSummaries of {infer_outs: string list}
  | ReplaceAttributes of
      { proc_uid: string
      ; proc_attributes: Sqlite3.Data.t
      ; cfg: Sqlite3.Data.t
      ; callees: Sqlite3.Data.t
      ; analysis: bool
      ; stored: DBWriterS.stored_inspector option }
  | ShrinkAnalysisDB
  | Start
  | StoreIssueLog of {checker: string; source_file: Sqlite3.Data.t; issue_log: Sqlite3.Data.t}
  | StoreSpec of
      { transaction: bool
      ; analysis_req: AnalysisRequest.t
      ; proc_uid: string
      ; proc_name: Sqlite3.Data.t
      ; merge_pulse_payload: old_pulse_payload:Sqlite3.Data.t option -> Sqlite3.Data.t list
      ; merge_report_summary: old_report_summary:Sqlite3.Data.t option -> Sqlite3.Data.t
      ; merge_summary_metadata: old_summary_metadata:Sqlite3.Data.t option -> Sqlite3.Data.t }
  | Terminate
  | UpdateReportSummary of
      { transaction: bool
      ; proc_uid: string
      ; merge_report_summary: old_report_summary:Sqlite3.Data.t option -> Sqlite3.Data.t }

let to_string = function
  | AddSourceFile _ ->
      "AddSourceFile"
  | Checkpoint ->
      "Checkpoint"
  | DeleteAllSpecs ->
      "DeleteAllSpecs"
  | DeleteAttributes _ ->
      "DeleteAttributes"
  | DeleteIssueLogs _ ->
      "DeleteIssueLogs"
  | DeleteSpecs _ ->
      "DeleteSpecs"
  | MarkAllSourceFilesStale ->
      "MarkAllSourceFilesStale"
  | MergeCaptures _ ->
      "MergeCaptures"
  | MergeSummaries _ ->
      "MergeSummaries"
  | ReplaceAttributes _ ->
      "ReplaceAttributes"
  | ShrinkAnalysisDB ->
      "ShrinkAnalysisDB"
  | Start ->
      "Start"
  | StoreIssueLog _ ->
      "StoreIssueLog"
  | StoreSpec _ ->
      "StoreSpec"
  | Terminate ->
      "Terminate"
  | UpdateReportSummary _ ->
      "UpdateReportSummary"


let pp fmt cmd = F.pp_print_string fmt (to_string cmd)

let perform = function
  | AddSourceFile {source_file; tenv; integer_type_widths; proc_names; textual; target} ->
      Implementation.add_source_file ~source_file ~tenv ~integer_type_widths ~proc_names ~textual
        ~target
  | Checkpoint ->
      Implementation.canonicalize ()
  | DeleteAllSpecs ->
      Implementation.delete_all_specs ()
  | DeleteAttributes {proc_uid} ->
      Implementation.delete_attributes ~proc_uid
  | DeleteIssueLogs {source_file} ->
      Implementation.delete_issue_logs ~source_file
  | DeleteSpecs {proc_uids} ->
      Implementation.delete_specs ~proc_uids
  | MarkAllSourceFilesStale ->
      Implementation.mark_all_source_files_stale ()
  | MergeCaptures {root; infer_deps_file} ->
      Implementation.merge_captures ~root ~infer_deps_file
  | MergeSummaries {infer_outs} ->
      Implementation.merge_summaries ~infer_outs
  | ReplaceAttributes {proc_uid; proc_attributes; cfg; callees; analysis; stored} ->
      Implementation.replace_attributes ~stored ~proc_uid ~proc_attributes ~cfg ~callees ~analysis
  | ShrinkAnalysisDB ->
      Implementation.shrink_analysis_db ()
  | Start ->
      Implementation.start ()
  | StoreIssueLog {checker; source_file; issue_log} ->
      Implementation.store_issue_log ~checker ~source_file ~issue_log
  | StoreSpec
      { transaction
      ; analysis_req
      ; proc_uid
      ; proc_name
      ; merge_pulse_payload
      ; merge_report_summary
      ; merge_summary_metadata } ->
      Implementation.store_spec ~transaction analysis_req ~proc_uid ~proc_name ~merge_pulse_payload
        ~merge_report_summary ~merge_summary_metadata
  | Terminate ->
      Implementation.terminate ()
  | UpdateReportSummary {transaction; proc_uid; merge_report_summary} ->
      Implementation.update_report_summary ~transaction ~proc_uid ~merge_report_summary ()

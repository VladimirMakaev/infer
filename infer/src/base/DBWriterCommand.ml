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

module Implementation : DBWriterS.S = struct
  let add_source_file =
    let source_file_store_statement =
      Database.register_statement CaptureDatabase
        {|
          INSERT OR REPLACE INTO source_files
          VALUES (:source, :tenv, :integer_type_widths, :proc_names, :freshly_captured, :textual, :target)
        |}
    in
    fun ~source_file ~tenv ~integer_type_widths ~proc_names ~textual ~target ->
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
    Database.get_database CaptureDatabase
    |> SqliteUtils.exec ~stmt:"UPDATE source_files SET freshly_captured = 0" ~log:"mark_all_stale"


  (** Of several rows for one procedure, the one kept is the one with a CFG, if any, then the one
      whose attributes are greatest (on a tie, merges keep the stored row and [replace_attributes]
      the new one); equal attributes need not mean equal CFGs or callees, so only the attributes
      kept do not depend on the order of the rows. Java procedures without a CFG record a
      [declaration]: when every row of such a procedure describes the same declaration, a captured
      row wins over rows made up for callees found on the classpath, since it records more about the
      same declaration (its file, whether it is native). Rows that disagree describe different
      versions of the procedure, and the first rule applies to all of them. To make the outcome
      independent of the order the rows arrive in, [declaration] becomes NULL once rows that
      disagree have been seen, and [classpath_attributes] keeps the greatest attributes that a
      captured row replaced.

      [declaration_statement] adds to [dst] the rows of [src] that record a declaration, by that
      rule; with [~existing_only], only those of procedures that [dst] has already. TRICK: older
      versions of sqlite (prior to version 3.15.0 (2016-10-14)) do not support row values, so the
      lexicographic orders are spelt out. *)
  let declaration_statement ?(existing_only = false) ~dst ~src ~replace_ties () =
    let sprintf = Printf.sprintf in
    let lt = if replace_ties then "<=" else "<" in
    (* the greatest attributes among both rows and the ones they kept *)
    let greatest =
      "NULLIF(MAX(COALESCE(main.proc_attributes, X''), COALESCE(main.classpath_attributes, X''), \
       sub.proc_attributes, COALESCE(sub.classpath_attributes, X'')), X'')"
    in
    let agreed = "main.declaration = sub.declaration" in
    (* the row kept: 1 for [sub], 2 for [main], 3 for the greatest attributes *)
    let side =
      sprintf
        "(CASE WHEN main.proc_uid IS NULL THEN 1 WHEN main.cfg IS NOT NULL THEN 2 WHEN %s THEN \
         CASE WHEN main.from_classpath > sub.from_classpath THEN 1 WHEN main.from_classpath < \
         sub.from_classpath THEN 2 WHEN main.proc_attributes %s sub.proc_attributes THEN 1 ELSE 2 \
         END ELSE 3 END)"
        agreed lt
    in
    let attributes =
      sprintf
        "(CASE %s WHEN 1 THEN sub.proc_attributes WHEN 2 THEN main.proc_attributes ELSE %s END)"
        side greatest
    in
    let from_classpath =
      sprintf
        "(CASE %s WHEN 1 THEN sub.from_classpath WHEN 2 THEN main.from_classpath ELSE CASE %s WHEN \
         main.proc_attributes THEN main.from_classpath WHEN sub.proc_attributes THEN \
         sub.from_classpath ELSE 1 END END)"
        side greatest
    in
    let declaration =
      sprintf
        "(CASE WHEN main.proc_uid IS NULL THEN sub.declaration WHEN main.cfg IS NOT NULL THEN NULL \
         WHEN %s THEN sub.declaration END)"
        agreed
    in
    let classpath_attributes =
      sprintf
        "(CASE WHEN main.proc_uid IS NULL THEN sub.classpath_attributes WHEN main.cfg IS NOT NULL \
         THEN NULL WHEN %s THEN NULLIF(%s, %s) END)"
        agreed greatest attributes
    in
    sprintf
      {|
        INSERT OR REPLACE INTO %s
        SELECT
          sub.proc_uid,
          %s,
          CASE %s WHEN 2 THEN main.cfg END,
          CASE %s WHEN 2 THEN main.callees ELSE sub.callees END,
          %s,
          %s,
          %s
        FROM %s AS sub %s JOIN %s AS main ON sub.proc_uid = main.proc_uid
        WHERE sub.declaration IS NOT NULL
          AND (%s <> 2 OR main.declaration IS NOT %s
               OR main.classpath_attributes IS NOT %s)
      |}
      dst attributes side side declaration from_classpath classpath_attributes src
      (if existing_only then "INNER" else "LEFT OUTER")
      dst side declaration classpath_attributes


  let merge_procedures_table ~db ~to_db ~db_file =
    (* Do the merge purely in SQL for great speed. The rows of procedures already in the main table
       that record a declaration go through [declaration_statement]. For the other rows, the query
       does a left join between the sub-table and the main one, and applies the same "more defined"
       logic as in [replace_attributes] in the cases where a proc_name is present in both the
       sub-table and the main one (main.proc_uid != NULL). All the rows that pass this filter are
       inserted/updated into the main table. *)
    let main_db = Database.get_database db in
    let log = Printf.sprintf "copying procedures of database '%s'" db_file in
    let dst = to_db ^ ".procedures" in
    (* most captures, eg any capture of C/C++/Objective-C, record no declaration: spare them the
       preparation of the much larger statement *)
    let records_declarations =
      Sqlite3.prepare main_db
        "SELECT EXISTS (SELECT 1 FROM attached.procedures WHERE declaration IS NOT NULL)"
      |> SqliteUtils.result_single_column_option main_db ~log
      |> function Some (Sqlite3.Data.INT n) -> not (Int64.equal n Int64.zero) | _ -> true
    in
    if records_declarations then
      SqliteUtils.exec main_db ~log
        ~stmt:
          (declaration_statement ~existing_only:true ~dst ~src:"attached.procedures"
             ~replace_ties:false () ) ;
    SqliteUtils.exec main_db ~log
      ~stmt:
        (Printf.sprintf
           {|
             INSERT OR REPLACE INTO %s
             SELECT
               sub.proc_uid,
               sub.proc_attributes,
               sub.cfg,
               sub.callees,
               sub.declaration,
               sub.from_classpath,
               sub.classpath_attributes
             FROM (
               attached.procedures AS sub
               LEFT OUTER JOIN %s AS main
               ON sub.proc_uid = main.proc_uid )
             WHERE
               main.proc_uid IS NULL
               OR
               (sub.declaration IS NULL
                AND ((main.cfg IS NOT NULL) < (sub.cfg IS NOT NULL)
                     OR
                     ((main.cfg IS NULL) = (sub.cfg IS NULL)
                      AND main.proc_attributes < sub.proc_attributes)))
           |}
           dst dst )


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
          Database.check_attached_procedures main_db ~db_name:"attached" ~db_file ;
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
            Database.check_attached_procedures main_db ~db_name:"attached" ~db_file ;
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
          INSERT OR REPLACE INTO procedures (proc_uid, proc_attributes, cfg, callees)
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
    let do_declaration_replace_statement db =
      Database.register_statement db "%s"
        (declaration_statement ~dst:"procedures"
           ~src:
             "(SELECT :uid AS proc_uid, :pattr AS proc_attributes, :callees AS callees, :decl AS \
              declaration, :classpath AS from_classpath, NULL AS classpath_attributes)"
           ~replace_ties:true () )
    in
    let declaration_replace_statement_adb = do_declaration_replace_statement AnalysisDatabase in
    let declaration_replace_statement_cdb = do_declaration_replace_statement CaptureDatabase in
    let select_definition_statement db =
      Database.register_statement db
        "SELECT proc_attributes FROM procedures WHERE proc_uid = :k AND cfg IS NOT NULL"
    in
    let select_definition_statement_adb = select_definition_statement AnalysisDatabase in
    let select_definition_statement_cdb = select_definition_statement CaptureDatabase in
    fun ~check_stored_definition ~proc_uid ~proc_attributes ~cfg ~callees ~declaration ~analysis ->
      Option.iter check_stored_definition ~f:(fun check ->
          let stmt =
            if analysis then select_definition_statement_adb else select_definition_statement_cdb
          in
          Database.with_registered_statement stmt ~f:(fun db select_stmt ->
              Sqlite3.bind select_stmt 1 (Sqlite3.Data.TEXT proc_uid)
              |> SqliteUtils.check_result_code db ~log:"select definition bind proc_uid" ;
              SqliteUtils.result_single_column_option ~finalize:false ~log:"select definition" db
                select_stmt )
          |> Option.iter ~f:check ) ;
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
      let run_declaration_query stmt (digest, from_classpath) =
        Database.with_registered_statement stmt ~f:(fun db replace_stmt ->
            let bind name value =
              Sqlite3.bind_name replace_stmt name value
              |> SqliteUtils.check_result_code db ~log:("replace declaration bind " ^ name)
            in
            bind ":uid" (Sqlite3.Data.TEXT proc_uid) ;
            bind ":pattr" proc_attributes ;
            bind ":callees" callees ;
            bind ":decl" (Sqlite3.Data.BLOB digest) ;
            bind ":classpath" (Sqlite3.Data.INT (if from_classpath then Int64.one else Int64.zero)) ;
            SqliteUtils.result_unit db ~finalize:false ~log:"replace_attributes" replace_stmt )
      in
      match declaration with
      | None ->
          if analysis then run_query attribute_replace_statement_adb
          else run_query attribute_replace_statement_cdb
      | Some declaration ->
          if analysis then run_declaration_query declaration_replace_statement_adb declaration
          else run_declaration_query declaration_replace_statement_cdb declaration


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
      ; declaration: (string * bool) option
      ; analysis: bool
      ; check_stored_definition: (Sqlite3.Data.t -> unit) option }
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
  | ReplaceAttributes
      {proc_uid; proc_attributes; cfg; callees; declaration; analysis; check_stored_definition} ->
      Implementation.replace_attributes ~check_stored_definition ~proc_uid ~proc_attributes ~cfg
        ~callees ~declaration ~analysis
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

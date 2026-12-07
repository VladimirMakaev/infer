(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd

let find =
  let select_statement db =
    Database.register_statement db "SELECT proc_attributes FROM procedures WHERE proc_uid = :k"
  in
  let select_statement_adb = select_statement AnalysisDatabase in
  let select_statement_cdb = select_statement CaptureDatabase in
  fun proc_uid ->
    let run_query select_stmt =
      Database.with_registered_statement select_stmt ~f:(fun db select_stmt ->
          Sqlite3.bind select_stmt 1 (Sqlite3.Data.TEXT proc_uid)
          |> SqliteUtils.check_result_code db ~log:"find bind proc name" ;
          SqliteUtils.result_single_column_option ~finalize:false ~log:"Attributes.find" db
            select_stmt
          |> Option.map ~f:ProcAttributes.SQLite.deserialize )
    in
    (* Since the procedure table can be updated in the analysis phase,
       we need to query both databases, analysisdb first *)
    IOption.if_none_evalopt
      ~f:(fun () -> run_query select_statement_cdb)
      (run_query select_statement_adb)


module Cache = Procname.Cache

(* Nothing writes the declarations during the analysis, so they are kept across the analysis of
   procedures, empty answers included, in a bounded cache. A procedure declared by many translation
   units has few distinct declarations. *)
let declared_nullability_cache : DeclaredNullability.t list Cache.t =
  let cache = Cache.create ~name:"declared_nullability" in
  Cache.set_lru_mode cache ~lru_limit:(Some Config.attributes_lru_max_size) ;
  cache


let load_declared_nullability =
  let select_statement =
    Database.register_statement CaptureDatabase
      "SELECT DISTINCT nullability FROM declared_nullability WHERE proc_uid = :k"
  in
  fun pname ->
    match Cache.lookup declared_nullability_cache pname with
    | Some declarations ->
        declarations
    | None ->
        let declarations =
          Database.with_registered_statement select_statement ~f:(fun db select_stmt ->
              Sqlite3.bind select_stmt 1 (Sqlite3.Data.TEXT (Procname.to_unique_id pname))
              |> SqliteUtils.check_result_code db ~log:"declared nullability bind proc_uid" ;
              SqliteUtils.result_fold_single_column_rows db ~finalize:false
                ~log:"declared nullability" select_stmt ~init:[] ~f:(fun declarations data ->
                  DeclaredNullability.SQLite.deserialize data :: declarations ) )
        in
        Cache.add declared_nullability_cache pname declarations ;
        declarations


let load_declared_nullability_of_unit =
  let select_statement =
    Database.register_statement CaptureDatabase
      {|
        SELECT nullability FROM declared_nullability
        WHERE proc_uid = :k AND translation_unit = :translation_unit
      |}
  in
  fun pname source_file ->
    Database.with_registered_statement select_statement ~f:(fun db select_stmt ->
        Sqlite3.bind select_stmt 1 (Sqlite3.Data.TEXT (Procname.to_unique_id pname))
        |> SqliteUtils.check_result_code db ~log:"declared nullability of unit bind proc_uid" ;
        Sqlite3.bind select_stmt 2 (SourceFile.SQLite.serialize source_file)
        |> SqliteUtils.check_result_code db ~log:"declared nullability of unit bind unit" ;
        SqliteUtils.result_single_column_option ~finalize:false ~log:"declared nullability of unit"
          db select_stmt
        |> Option.map ~f:DeclaredNullability.SQLite.deserialize )


(* What the declarations of a translation unit being captured say about nullability, written
   together once the translation unit is stored, so that they replace those of an earlier capture
   of it, including by none. *)
let pending_declared_nullability : (string * DeclaredNullability.t) list SourceFile.Hash.t =
  SourceFile.Hash.create 1


let store_declared_nullability source_file =
  let rows =
    SourceFile.Hash.find_opt pending_declared_nullability source_file |> Option.value ~default:[]
  in
  SourceFile.Hash.remove pending_declared_nullability source_file ;
  DBWriter.replace_declared_nullability
    ~translation_unit:(SourceFile.SQLite.serialize source_file)
    ~rows:
      (List.rev_map rows ~f:(fun (proc_uid, nullability) ->
           (proc_uid, DeclaredNullability.SQLite.serialize nullability) ) )


let load, clear_cache, store, set_lru_limit =
  (* capture DB attribute cache: only keeps positive entries as analysis may add entries *)
  let cache : ProcAttributes.t Cache.t = Cache.create ~name:"attributes" in
  let load_from_uid uid =
    let result = find uid in
    Option.iter result ~f:(fun attrs -> Cache.add cache (ProcAttributes.get_proc_name attrs) attrs) ;
    result
  in
  let load pname =
    Dependencies.record_pname_dep Other pname ;
    match Cache.lookup cache pname with
    | Some _ as result ->
        result
    | None -> (
      match load_from_uid (Procname.to_unique_id pname) with
      | None ->
          MissingDependencies.record_procname pname ;
          None
      | some ->
          some )
  in
  let clear_cache () = Cache.clear cache in
  let store ?check_stored_definition ~proc_desc (attr : ProcAttributes.t) ~analysis =
    if attr.is_defined && Option.is_none proc_desc then
      Logging.die InternalError "Was given DEFINED procedure without procdesc: %a@."
        ProcAttributes.pp attr ;
    if (not attr.is_defined) && Option.is_some proc_desc then
      Logging.die InternalError
        "Was given UNDEFINED procedure WITH procdesc:@\nAttributes:%a@\nProcdesc:%a@."
        ProcAttributes.pp attr (Pp.option Procdesc.pp_signature) proc_desc ;
    let check_stored_definition =
      Option.map check_stored_definition ~f:(fun check stored ->
          check (ProcAttributes.SQLite.deserialize stored) )
    in
    Procdesc.replace_attributes_degrading ~check_stored_definition ~proc_desc attr ~analysis ;
    (* the row above may hold another file's declaration: keep what this one says *)
    if (not attr.is_defined) && (not analysis) && DeclaredNullability.records attr.proc_name then
      DeclaredNullability.of_attributes attr
      |> Option.iter ~f:(fun nullability ->
          let source_file = attr.translation_unit in
          let rows =
            SourceFile.Hash.find_opt pending_declared_nullability source_file
            |> Option.value ~default:[]
          in
          SourceFile.Hash.replace pending_declared_nullability source_file
            ((Procname.to_unique_id attr.proc_name, nullability) :: rows) ) ;
    Cache.remove cache attr.proc_name
  in
  let set_lru_limit ~lru_limit =
    Cache.set_lru_mode cache ~lru_limit ;
    Cache.set_lru_mode declared_nullability_cache ~lru_limit
  in
  (load, clear_cache, store, set_lru_limit)


let load_exn pname = Option.value_exn (load pname)

let load_formal_types pname =
  match load pname with Some {formals} -> List.map formals ~f:snd3 | None -> []


let is_no_return pname = match load pname with Some {is_no_return} -> is_no_return | _ -> false

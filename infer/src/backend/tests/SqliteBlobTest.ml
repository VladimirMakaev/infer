(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
module F = Format

(* What a fallback logs is part of the expected output, but not the size of what it could not
   store, which depends on how values marshal. *)
module Expect_test_config = struct
  include Expect_test_config

  let rec sanitize output =
    let size = " needs " and limit = " byte limit" in
    match String.substr_index output ~pattern:size with
    | None ->
        output
    | Some start -> (
      match String.substr_index output ~pos:start ~pattern:limit with
      | Some stop when not (String.mem (String.sub output ~pos:start ~len:(stop - start)) '\n') ->
          String.prefix output start ^ " is too big"
          ^ sanitize (String.drop_prefix output (stop + String.length limit))
      | _ ->
          let next = start + String.length size in
          String.prefix output next ^ sanitize (String.drop_prefix output next) )
end

(* What storing a value does: it is stored, or it is refused as too big to store, which every caller
   handles by storing less, or something else escapes. *)
let store serialize =
  match serialize () with
  | Sqlite3.Data.BLOB blob ->
      F.printf "stored a blob of %d bytes@." (String.length blob)
  | Sqlite3.Data.NULL ->
      F.printf "stored NULL@."
  | _ ->
      F.printf "stored something else@."
  | exception SqliteUtils.DataTooBig why ->
      F.printf "too big: %a@." SqliteUtils.pp_too_big why
  | exception exn ->
      F.printf "escaped: %s@." (Exn.to_string exn)


(* stands for [Marshal.to_string] failing on a value too large for it *)
let out_of_memory () = raise Out_of_memory

module Ints = SqliteUtils.MarshalledDataNOTForComparison (struct
  type t = int list
end)

module OptionalInts = SqliteUtils.MarshalledNullableDataNOTForComparison (struct
  type t = int list
end)

module Closures = SqliteUtils.MarshalledDataNOTForComparison (struct
  type t = unit -> unit
end)

let%expect_test "marshalling that runs out of memory is a value too big to store" =
  store (fun () -> SqliteUtils.blob_of_marshalled out_of_memory) ;
  [%expect {| too big: failed: ("Out of memory") |}]


let%expect_test "marshalling that fails on a value too large for its format is too big to store" =
  store (fun () ->
      SqliteUtils.blob_of_marshalled (fun () -> raise (Failure "output_value: object too big")) ) ;
  [%expect {| too big: failed: (Failure "output_value: object too big") |}]


let%expect_test "values that marshal are stored" =
  store (fun () -> Ints.serialize [1; 2; 3]) ;
  store (fun () -> OptionalInts.serialize (Some [1; 2; 3])) ;
  store (fun () -> OptionalInts.serialize None) ;
  ( match Ints.serialize [1; 2; 3] |> Ints.deserialize with
  | [1; 2; 3] ->
      F.printf "read back@."
  | _ ->
      F.printf "read back something else@." ) ;
  [%expect
    {|
    stored a blob of 27 bytes
    stored a blob of 27 bytes
    stored NULL
    read back
    |}]


let%expect_test "a closure or an interrupt is not a value too big to store" =
  store (fun () -> Closures.serialize (fun () -> ())) ;
  store (fun () -> SqliteUtils.blob_of_marshalled (fun () -> raise Stdlib.Sys.Break)) ;
  [%expect
    {|
    escaped: (Invalid_argument "output_value: functional value")
    escaped: Sys.Break
    |}]


(* A transaction that raises is rolled back, and then the exception that made it roll back is the
   one that propagates, with its backtrace, whatever happens to the rollback. A rollback that fails
   is logged. *)
let%test_module "rolling back a transaction" =
  ( module struct
    let () = Stdlib.Printexc.record_backtrace true

    (* raised from this file, so that the backtrace says where it comes from *)
    let fail_too_big () = raise (SqliteUtils.DataTooBig (MarshallingFailed Out_of_memory))

    let open_db () =
      let db = Sqlite3.db_open ":memory:" in
      SqliteUtils.exec db ~log:"create" ~stmt:"CREATE TABLE t (x INTEGER)" ;
      db


    let insert db = SqliteUtils.exec db ~log:"insert" ~stmt:"INSERT INTO t VALUES (1)"

    let print_rows db =
      match
        Sqlite3.prepare db "SELECT count(*) FROM t"
        |> SqliteUtils.result_single_column_option db ~log:"count"
      with
      | Some (Sqlite3.Data.INT rows) ->
          F.printf "rows: %Ld@." rows
      | _ ->
          F.printf "rows: unknown@."


    let attempt what db f =
      match SqliteUtils.transaction db ~f with
      | () ->
          F.printf "%s: done@." what
      | exception exn ->
          let raised_in =
            Stdlib.Printexc.(get_raw_backtrace () |> backtrace_slots)
            |> Option.bind ~f:(Array.find_map ~f:Stdlib.Printexc.Slot.location)
            |> Option.value_map ~default:"nowhere" ~f:(fun {Stdlib.Printexc.filename} ->
                Filename.basename filename )
          in
          let exn =
            match exn with
            | SqliteUtils.DataTooBig why ->
                F.asprintf "too big: %a" SqliteUtils.pp_too_big why
            | exn ->
                Exn.to_string exn
          in
          F.printf "%s: escaped: %s, raised in %s@." what exn raised_in


    let%expect_test "a transaction that raises is rolled back" =
      let db = open_db () in
      attempt "insert, fail" db (fun () ->
          insert db ;
          fail_too_big () ) ;
      attempt "insert" db (fun () -> insert db) ;
      print_rows db ;
      [%expect
        {|
        insert, fail: escaped: too big: failed: ("Out of memory"), raised in SqliteBlobTest.ml
        insert: done
        rows: 1
        |}]


    let%expect_test "a transaction SQLite rolled back already" =
      let db = open_db () in
      attempt "insert, roll back, fail" db (fun () ->
          insert db ;
          Sqlite3.exec db "ROLLBACK" |> ignore ;
          fail_too_big () ) ;
      attempt "insert" db (fun () -> insert db) ;
      print_rows db ;
      [%expect
        {|
        insert, roll back, fail: escaped: too big: failed: ("Out of memory"), raised in SqliteBlobTest.ml
        insert: done
        rows: 1
        |}]


    let%expect_test "a transaction whose rollback fails" =
      let db = open_db () in
      attempt "insert, close the database, fail" db (fun () ->
          insert db ;
          Sqlite3.db_close db |> ignore ;
          fail_too_big () ) ;
      [%expect
        {|
        insert, close the database, fail: escaped: too big: failed: ("Out of memory"), raised in SqliteBlobTest.ml
        Rolling back a transaction failed: ("Sqlite3.Error(\"Sqlite3.exec called with closed database\")")
        |}]
  end )


(* Writes without the DB writer process ([--no-dbwriter]). A summary stored or updated through
   [Summary.OnDisk] is written in a transaction, inside which its report is merged with the stored
   one. A report that does not fit there must leave the stored one, and the one in memory, as they
   were, and the next writes must go through. *)
let%test_module "writes that do not fit" =
  ( module struct
    let () =
      (* Start from a new results directory: the tests share the one in the directory they run in,
         and a test that logs an internal error writes statistics there, which leaves a directory
         that [ResultsDir.remove_results_dir] refuses to remove as not a results directory. *)
      Utils.rmtree Config.results_dir ;
      ResultsDir.create_results_dir () ;
      DBWriterProcess.override_use_daemon false ;
      DBWriter.start ()


    let source_file = SourceFile.create "source_file_of_the_summaries"

    (* a captured procedure: a report needs its attributes *)
    let procedure name =
      let cfg = Cfg.create () in
      let pname = Procname.from_string_c_fun name in
      let attributes = {(ProcAttributes.default source_file pname) with is_defined= true} in
      let pdesc = Cfg.create_proc_desc cfg attributes in
      let start_node = Procdesc.create_node pdesc Location.dummy Procdesc.Node.Start_node [] in
      let exit_node = Procdesc.create_node pdesc Location.dummy Procdesc.Node.Exit_node [] in
      Procdesc.node_set_succs pdesc start_node ~normal:[exit_node] ~exn:[] ;
      Procdesc.set_start_node pdesc start_node ;
      Procdesc.set_exit_node pdesc exit_node ;
      Cfg.store source_file cfg ;
      pdesc


    (* an issue whose message is [length] times [c]: the size of a report is mostly its messages *)
    let log_issue pdesc err_log c length =
      Reporting.log_issue pdesc err_log ~loc:Location.dummy Pulse
        (IssueType.nullptr_dereference ~latent:false)
        (String.make length c)


    let summary_with pdesc issues =
      let summary = Summary.OnDisk.empty (Procdesc.get_proc_name pdesc) in
      List.iter issues ~f:(fun (c, length) -> log_issue pdesc summary.err_log c length) ;
      summary


    let issues err_log = Errlog.fold (fun _ _ n -> n + 1) err_log 0

    let issues_of pdesc =
      Summary.OnDisk.get AnalysisRequest.all (Procdesc.get_proc_name pdesc)
      |> Option.value_map ~default:(-1) ~f:(fun (summary : Summary.t) -> issues summary.err_log)


    let print_in_memory what pdesc = F.printf "%s: %d issue(s) in memory@." what (issues_of pdesc)

    let print_stored what pdesc =
      Summary.OnDisk.clear_cache () ;
      F.printf "%s: %d issue(s) stored@." what (issues_of pdesc)


    let%expect_test "issues added to a report that then does not fit" =
      let p = procedure "p" in
      SqliteUtils.with_max_blob_size 10000 ~f:(fun () ->
          Summary.OnDisk.store AnalysisRequest.all (summary_with p [('a', 5000)]) |> ignore ;
          let more_issues = Errlog.empty () in
          log_issue p more_issues 'b' 6000 ;
          (* each report fits, both together do not *)
          Summary.OnDisk.add_errlog (Procdesc.get_proc_name p) more_issues ;
          print_in_memory "p, issues added" p ;
          (* the summary in memory is what a specialization of [p] starts from *)
          let summary =
            Summary.OnDisk.get AnalysisRequest.all (Procdesc.get_proc_name p)
            |> Option.value_exn
            |> Summary.OnDisk.store AnalysisRequest.all
          in
          F.printf "stored again: %d issue(s)@." (issues summary.err_log) ;
          let q = procedure "q" in
          Summary.OnDisk.store AnalysisRequest.all (summary_with q [('c', 100)]) |> ignore ;
          print_stored "p" p ;
          print_stored "q" q ) ;
      [%expect
        {|
        p, issues added: 1 issue(s) in memory
        stored again: 1 issue(s)
        p: 1 issue(s) stored
        q: 1 issue(s) stored
        Serialising the report of p with the issues added to it is too big; keeping the stored one
        |}]


    (* Storing a summary that does not fit stores an empty one, merged with the stored report. When
       even that does not fit, nothing is written, once. *)
    let%expect_test "a summary whose stored report alone no longer fits" =
      let r = procedure "r" in
      Summary.OnDisk.store AnalysisRequest.all (summary_with r [('d', 8000)]) |> ignore ;
      (* the stored report alone does not fit, a report with a short issue does *)
      SqliteUtils.with_max_blob_size 7000 ~f:(fun () ->
          Summary.OnDisk.store AnalysisRequest.all (summary_with r []) |> ignore ;
          print_in_memory "r" r ;
          let s = procedure "s" in
          Summary.OnDisk.store AnalysisRequest.all (summary_with s [('e', 100)]) |> ignore ;
          print_stored "r" r ;
          print_stored "s" s ) ;
      [%expect
        {|
        r: 1 issue(s) in memory
        r: 1 issue(s) stored
        s: 1 issue(s) stored
        Serialising the summary of r is too big; writing an empty summary instead
        Serialising the empty summary of r merged with the stored one is too big; keeping the stored one
        |}]


    (* The row of a source file that several captures of one capture event record: the procedure
       list is the merge of theirs. A capture whose merge does not fit keeps the row's list as it is
       when it writes, which another capture may have extended after this one read it. *)

    let twice = SourceFile.create "source_file_captured_twice"

    let names names = List.map names ~f:Procname.from_string_c_fun |> Procname.SQLiteList.serialize

    let write proc_names =
      DBWriter.add_source_file
        ~source_file:(SourceFile.SQLite.serialize twice)
        ~tenv:(Tenv.SQLite.serialize (Tenv.FileLocal (Tenv.create ())))
        ~integer_type_widths:Sqlite3.Data.NULL ~proc_names ~textual:Sqlite3.Data.NULL
        ~target:Sqlite3.Data.NULL


    let print_listed () =
      SourceFiles.proc_names_of_source twice
      |> List.map ~f:Procname.to_string |> String.concat ~sep:", " |> F.printf "listed: [%s]@."


    let%expect_test "two captures read the row, the first merges, the second does not fit" =
      write (Merged (names ["a"])) ;
      write (Merged (names ["a"; "b"])) ;
      write (KeepStored {empty= names []}) ;
      print_listed () ;
      [%expect {| listed: [a, b] |}]


    let%expect_test "nothing to keep from an earlier capture event" =
      SourceFiles.mark_all_stale () ;
      write (KeepStored {empty= names []}) ;
      print_listed () ;
      [%expect {| listed: [] |}]


    (* The type environment of the row merges those of the captures too. When the merge does not
       fit, the one of the capture that writes is stored: its procedures are captured with it. *)

    let typename name = Typ.CStruct (QualifiedCppName.of_qual_string name)

    let types_of name =
      let tenv = Tenv.create () in
      let fields =
        List.init 300 ~f:(fun i ->
            let field = Printf.sprintf "%s_field_with_a_name_long_enough_to_count_%d" name i in
            Struct.mk_field (Fieldname.make (typename name) field) StdTyp.int )
      in
      Tenv.mk_struct tenv ~fields (typename name) |> ignore ;
      Tenv.FileLocal tenv


    let size_of tenv =
      match Tenv.SQLite.serialize (Tenv.normalize tenv) with
      | Sqlite3.Data.BLOB blob ->
          String.length blob
      | _ ->
          0


    let[@alert "-tenv"] stored_types source_file = Tenv.load source_file |> Option.value_exn

    let%expect_test "two captures whose merged types do not fit" =
      let big_types = SourceFile.create "source_file_with_big_types" in
      (* each fits, the merge of both does not *)
      let limit = 3 * Int.max (size_of (types_of "first")) (size_of (types_of "second")) / 2 in
      SqliteUtils.with_max_blob_size limit ~f:(fun () ->
          SourceFiles.add big_types (Cfg.create ()) (types_of "first") None ;
          SourceFiles.add big_types (Cfg.create ()) (types_of "second") None ) ;
      let stored = stored_types big_types in
      List.iter ["first"; "second"] ~f:(fun name ->
          Tenv.lookup stored (typename name)
          |> Option.value_map ~default:"not stored" ~f:(fun _ -> "stored")
          |> F.printf "%s: %s@." name ) ;
      [%expect
        {|
        first: not stored
        second: stored
        Serialising the type environment of source_file_with_big_types merged with the stored one is too big; storing the one of this capture
        |}]
  end )

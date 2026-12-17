(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
module F = Format

let%test_module "analysis_failures" =
  ( module struct
    (* source file names without a path or an extension: only the strings matter here *)
    let widget = SourceFile.create "widget"

    let gadget = SourceFile.create "gadget"

    let record ?specialization ?(translation_unit = widget) ~file ~line name exn =
      AnalysisFailures.record ~translation_unit
        ~loc:{(Location.none file) with line}
        (Procname.from_string_c_fun name) specialization exn


    let summary ?(workers_without_stats = 0) ~ondemand_procs_failed ts =
      AnalysisFailures.summarize ~ondemand_procs_failed ~workers_without_stats ts


    let print summary =
      AnalysisFailures.to_json summary |> Yojson.Safe.pretty_to_string |> F.printf "%s@."


    exception Unprintable of string

    let only_entry summary =
      match AnalysisFailures.to_json summary |> Yojson.Safe.Util.member "failed_procedures" with
      | `List [entry] ->
          entry
      | _ ->
          `Null


    let%expect_test "a run without failures" =
      AnalysisFailures.reset () ;
      print (summary ~ondemand_procs_failed:0 [AnalysisFailures.get ()]) ;
      [%expect
        {|
        {
          "version": 1,
          "ondemand_procs_failed": 0,
          "workers_without_stats": 0,
          "failed_procedures": []
        } |}]


    let%expect_test "nothing to analyze" =
      print AnalysisFailures.nothing_analyzed ;
      [%expect
        {|
        {
          "version": 1,
          "ondemand_procs_failed": 0,
          "workers_without_stats": 0,
          "failed_procedures": []
        } |}]


    let%expect_test "failures of two workers are merged, sorted and counted" =
      AnalysisFailures.reset () ;
      (* the names sort halt, spin, turn, but the entries go by file and then line (7 before 30) *)
      record ~file:widget ~line:30 "turn" (Failure "first") ;
      record ~file:gadget ~line:12 ~translation_unit:gadget "spin" (Invalid_argument "index") ;
      record ~file:widget ~line:7 "halt" (Failure "halt\nsecond line") ;
      let worker1 = AnalysisFailures.get () in
      AnalysisFailures.reset () ;
      (* the same procedure again in another worker, with another message *)
      record ~file:widget ~line:30 "turn" (Failure "again") ;
      (* the same procedure in a specialization of its own *)
      record ~file:widget ~line:30 "turn"
        ~specialization:(Specialization.Pulse Specialization.Pulse.bottom) Stack_overflow ;
      let worker2 = AnalysisFailures.get () in
      AnalysisFailures.reset () ;
      print (summary ~ondemand_procs_failed:5 ~workers_without_stats:1 [worker1; worker2]) ;
      [%expect
        {|
        {
          "version": 1,
          "ondemand_procs_failed": 5,
          "workers_without_stats": 1,
          "failed_procedures": [
            {
              "procedure": "spin",
              "procedure_id": "spin",
              "specialization": null,
              "file": "gadget",
              "line": 12,
              "translation_unit": "gadget",
              "times": 1,
              "exception": "(Invalid_argument index)"
            },
            {
              "procedure": "halt",
              "procedure_id": "halt",
              "specialization": null,
              "file": "widget",
              "line": 7,
              "translation_unit": "widget",
              "times": 1,
              "exception": "(Failure  \"halt\\"
            },
            {
              "procedure": "turn",
              "procedure_id": "turn",
              "specialization": null,
              "file": "widget",
              "line": 30,
              "translation_unit": "widget",
              "times": 2,
              "exception": "(Failure again)"
            },
            {
              "procedure": "turn",
              "procedure_id": "turn",
              "specialization": "Pulse()",
              "file": "widget",
              "line": 30,
              "translation_unit": "widget",
              "times": 1,
              "exception": "(\"Stack overflow\")"
            }
          ]
        }
        |}]


    let%expect_test "the order of the workers does not change the file" =
      AnalysisFailures.reset () ;
      record ~file:widget ~line:30 "turn" (Failure "first") ;
      let worker1 = AnalysisFailures.get () in
      AnalysisFailures.reset () ;
      record ~file:widget ~line:30 "turn" (Failure "again") ;
      record ~file:widget ~line:7 "halt" (Failure "halt") ;
      let worker2 = AnalysisFailures.get () in
      AnalysisFailures.reset () ;
      let to_string ts =
        AnalysisFailures.to_json (summary ~ondemand_procs_failed:3 ts) |> Yojson.Safe.to_string
      in
      F.printf "%b@." (String.equal (to_string [worker1; worker2]) (to_string [worker2; worker1])) ;
      [%expect {| true |}]


    let%expect_test "the exception is its first line, printable ASCII, at most 300 bytes" =
      let exception_of exn =
        AnalysisFailures.reset () ;
        record ~file:widget ~line:1 "f" exn ;
        let failures = AnalysisFailures.get () in
        AnalysisFailures.reset () ;
        Yojson.Safe.Util.(
          only_entry (summary ~ondemand_procs_failed:1 [failures])
          |> member "exception" |> to_string )
      in
      let show text =
        F.printf "%d bytes, printable ASCII: %b@.%s@." (String.length text)
          (String.for_all text ~f:(fun c -> Char.(c >= ' ' && c <= '~')))
          (String.prefix text 70)
      in
      (* a long payload goes to the second line of [Exn.to_string] *)
      show (exception_of (Invalid_argument ("index 11 out of bounds " ^ String.make 400 'a'))) ;
      (* an exception without an s-expression converter prints as one atom, on one long line *)
      show (exception_of (Unprintable ("euro \xe2\x82\xac, tab \t, " ^ String.make 400 'b'))) ;
      [%expect
        {|
        17 bytes, printable ASCII: true
        (Invalid_argument
        300 bytes, printable ASCII: true
        ("Unprintable(\"euro \\226\\130\\172, tab \\t, bbbbbbbbbbbbbbbbbbbbbbb
        |}]


    let%expect_test "a file outside the project root is relative to it too" =
      AnalysisFailures.reset () ;
      let outside = SourceFile.from_abs_path ~warn_on_error:false "/outside/the/project/root" in
      record ~file:outside ~translation_unit:outside ~line:3 "f" (Failure "f") ;
      let failures = AnalysisFailures.get () in
      AnalysisFailures.reset () ;
      let entry = only_entry (summary ~ondemand_procs_failed:1 [failures]) in
      List.iter ["file"; "translation_unit"] ~f:(fun field ->
          let path = Yojson.Safe.Util.(member field entry |> to_string) in
          F.printf "%s: relative %b, ends with the file %b@." field (Filename.is_relative path)
            (String.is_suffix path ~suffix:"/outside/the/project/root") ) ;
      [%expect
        {|
        file: relative true, ends with the file true
        translation_unit: relative true, ends with the file true
        |}]


    let%expect_test "names that are not UTF-8 stay distinct and their bytes are kept" =
      AnalysisFailures.reset () ;
      (* a name with the byte 0xff, and a UTF-8 name spelling that byte as the text \xff *)
      let with_byte = SourceFile.create "first\xff" in
      let with_text = SourceFile.create "first\\xff" in
      let utf_8 = SourceFile.create "caf\xc3\xa9" in
      record ~file:with_byte ~translation_unit:with_byte ~line:1 "f" (Failure "f") ;
      record ~file:with_text ~translation_unit:with_text ~line:1 "h" (Failure "h") ;
      record ~file:utf_8 ~translation_unit:utf_8 ~line:1 "k" (Failure "k") ;
      (* two procedures whose names differ only in a byte that is not UTF-8, and the text \xff *)
      record ~file:widget ~line:2 "g\xfe" (Failure "g") ;
      record ~file:widget ~line:3 "g\xff" (Failure "g") ;
      record ~file:widget ~line:4 "g\\xff" (Failure "g") ;
      let failures = AnalysisFailures.get () in
      AnalysisFailures.reset () ;
      let text =
        AnalysisFailures.to_json (summary ~ondemand_procs_failed:6 [failures])
        |> Yojson.Safe.to_string
      in
      F.printf "the file is UTF-8: %b@." (Stdlib.String.is_valid_utf_8 text) ;
      let json = Yojson.Safe.from_string text in
      let open Yojson.Safe.Util in
      let entries = member "failed_procedures" json |> to_list in
      F.printf "count: %d, entries: %d@."
        (member "ondemand_procs_failed" json |> to_int)
        (List.length entries) ;
      let bytes_of_hex hex =
        String.init
          (String.length hex / 2)
          ~f:(fun i -> Char.of_int_exn (Int.of_string ("0x" ^ String.sub hex ~pos:(2 * i) ~len:2)))
      in
      List.iter entries ~f:(fun entry ->
          F.printf "%s, file %s, times %d"
            (member "procedure" entry |> to_string)
            (member "file" entry |> to_string)
            (member "times" entry |> to_int) ;
          ( match member "raw_hex" entry with
          | `Assoc fields ->
              List.iter fields ~f:(fun (field, hex) ->
                  F.printf ", %s bytes %S" field (bytes_of_hex (to_string hex)) )
          | _ ->
              () ) ;
          F.printf "@." ) ;
      [%expect
        {|
        the file is UTF-8: true
        count: 6, entries: 6
        k, file café, times 1
        h, file first\xff, times 1
        f, file first�, times 1, file bytes "first\255", translation_unit bytes "first\255"
        g�, file widget, times 1, procedure bytes "g\254", procedure_id bytes "g\254"
        g�, file widget, times 1, procedure bytes "g\255", procedure_id bytes "g\255"
        g\xff, file widget, times 1
        |}]


    let%expect_test "writing and deleting the file never raise" =
      let dir = IFilename.temp_dir "analysis_failures" "" in
      let path = dir ^/ "analysis_failures.json" in
      let show what result =
        F.printf "%s: %s@." what (match result with Ok () -> "ok" | Error _ -> "error")
      in
      let entries () =
        Stdlib.Sys.readdir dir |> Array.to_list |> List.sort ~compare:String.compare
      in
      show "delete a missing file" (AnalysisFailures.remove_file path) ;
      show "write" (AnalysisFailures.write_file path AnalysisFailures.nothing_analyzed) ;
      F.printf "the file is the JSON: %b@."
        (Yojson.Safe.equal (Yojson.Safe.from_file path)
           (AnalysisFailures.to_json AnalysisFailures.nothing_analyzed) ) ;
      show "delete" (AnalysisFailures.remove_file path) ;
      Unix.mkdir path ~perm:0o755 ;
      show "write over a directory"
        (AnalysisFailures.write_file path AnalysisFailures.nothing_analyzed) ;
      show "delete a directory" (AnalysisFailures.remove_file path) ;
      F.printf "left in the directory: %s@." (String.concat ~sep:", " (entries ())) ;
      Unix.rmdir path ;
      show "write into a missing directory"
        (AnalysisFailures.write_file
           (dir ^/ "missing" ^/ "analysis_failures.json")
           AnalysisFailures.nothing_analyzed ) ;
      Unix.rmdir dir ;
      [%expect
        {|
        delete a missing file: ok
        write: ok
        the file is the JSON: true
        delete: ok
        write over a directory: error
        delete a directory: error
        left in the directory: analysis_failures.json
        write into a missing directory: error
        |}]


    let%expect_test "publishing fails closed only when an earlier file may be left in place" =
      let dir = IFilename.temp_dir "analysis_failures" "" in
      let print_outcome what outcome =
        F.printf "%s: %s@." what
          ( match (outcome : AnalysisFailures.publish_outcome) with
          | Written ->
              "written"
          | Not_written _ ->
              "not written"
          | Old_file_left _ ->
              "fail closed"
          | Old_file_maybe_left _ ->
              "fail closed, the lookup failed" )
      in
      (* what is left at a path whose write failed: the write itself need not fail here *)
      let after_failed_write ?(previous_removed = false) what path =
        AnalysisFailures.classify_failed_write ~previous_removed path ~write_error:"cannot write"
        |> print_outcome what
      in
      let publish what path =
        AnalysisFailures.publish_to ~previous_removed:false path AnalysisFailures.nothing_analyzed
        |> print_outcome what
      in
      (* the file of an earlier complete analysis, which says that nothing failed *)
      let old_file = dir ^/ "earlier.json" in
      Out_channel.write_all old_file
        ~data:(AnalysisFailures.to_json AnalysisFailures.nothing_analyzed |> Yojson.Safe.to_string) ;
      after_failed_write "an earlier file" old_file ;
      after_failed_write "an earlier file, though this analysis deleted one" ~previous_removed:true
        old_file ;
      let link = dir ^/ "link.json" in
      IUnix.symlink ~target:old_file ~link_name:link () ;
      after_failed_write "a link to it" link ;
      (* a link to itself: the lookup fails without telling what is there, as an I/O error does *)
      let loop = dir ^/ "loop.json" in
      IUnix.symlink ~target:loop ~link_name:loop () ;
      after_failed_write "a failed lookup" loop ;
      after_failed_write "a failed lookup, but this analysis deleted the earlier file"
        ~previous_removed:true loop ;
      publish "a missing directory" (dir ^/ "missing" ^/ "analysis_failures.json") ;
      publish "a file in place of the directory" (old_file ^/ "analysis_failures.json") ;
      let path = dir ^/ "analysis_failures.json" in
      Unix.mkdir path ~perm:0o755 ;
      publish "a directory" path ;
      Unix.rmdir path ;
      publish "a writable directory" path ;
      List.iter [loop; link; old_file; path] ~f:Unix.unlink ;
      Unix.rmdir dir ;
      [%expect
        {|
        an earlier file: fail closed
        an earlier file, though this analysis deleted one: fail closed
        a link to it: fail closed
        a failed lookup: fail closed, the lookup failed
        a failed lookup, but this analysis deleted the earlier file: not written
        a missing directory: not written
        a file in place of the directory: not written
        a directory: not written
        a writable directory: written
        |}]
  end )


let%test_module "process_pool_final_messages" =
  ( module struct
    let%expect_test "a final message that cannot be read does not stop the reading of the others" =
      let pipe () =
        let r, w = Unix.pipe () in
        (Unix.in_channel_of_descr r, Unix.out_channel_of_descr w)
      in
      let r0, w0 = pipe () in
      let r1, w1 = pipe () in
      (* both larger than a pipe buffer: each writer can only finish once its channel is read *)
      let garbage = String.make 200_000 'g' in
      let large = String.make 1_000_000 'x' in
      Out_channel.flush stdout ;
      match IUnix.fork () with
      | `In_the_child ->
          In_channel.close r0 ;
          In_channel.close r1 ;
          Out_channel.output_string w0 garbage ;
          Out_channel.close w0 ;
          ProcessPool.write_final_message w1 ~slot:1 (Some large) ;
          Out_channel.close w1 ;
          Unix._exit 0
      | `In_the_parent pid ->
          Out_channel.close w0 ;
          Out_channel.close w1 ;
          let results =
            ProcessPool.read_final_messages ~keep_going:true [r0; r1] ~on_crash:(fun _ -> None)
          in
          let status = IUnix.waitpid pid in
          Array.iteri results ~f:(fun i result ->
              F.printf "worker %d: %s@." i
                ( match result with
                | None ->
                    "none"
                | Some s ->
                    F.sprintf "%d bytes" (String.length s) ) ) ;
          F.printf "child: %s@." (IUnix.Exit_or_signal.to_string_hum status) ;
          [%expect
            {|
            worker 0: none
            worker 1: 1000000 bytes
            child: exited normally
            error reading 0th final values from children
            |}]


    let%expect_test "a message cut short in its header or its body tells that its worker has exited"
        =
      let buffer = Bytes.create 65535 in
      let message = Marshal.to_string "a message" [] in
      let read_after_writing bytes =
        let r, w = Unix.pipe () in
        ignore (Unix.write_substring w ~buf:bytes ~pos:0 ~len:(String.length bytes) : int) ;
        Unix.close w ;
        let update : string option = ProcessPool.read_update r ~buffer in
        Unix.close r ;
        Option.value update ~default:"none, the worker has exited"
      in
      F.printf "the whole message: %s@." (read_after_writing message) ;
      F.printf "nothing: %s@." (read_after_writing "") ;
      F.printf "half a header: %s@." (read_after_writing (String.prefix message 10)) ;
      F.printf "a header and part of the body: %s@."
        (read_after_writing (String.prefix message (Marshal.header_size + 3))) ;
      [%expect
        {|
        the whole message: a message
        nothing: none, the worker has exited
        half a header: none, the worker has exited
        a header and part of the body: none, the worker has exited
        |}]
  end )

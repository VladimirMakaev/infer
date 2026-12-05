(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd

let%test_module "encoding of the end locations of a RacerD report" =
  ( module struct
    (* a deep copy, as a separate deserialization (of another summary, say) gives back *)
    let copy x = Marshal.from_string (Marshal.to_string x []) 0

    let file = SourceFile.create "codetoanalyze/cpp/racerd/protected_methods.cpp"

    let at file line = {(Location.none file) with line; col= 5}

    let read = at file 89

    (* points at the very file name [read] points at, as when both come from one summary *)
    let write_shared_file = at file 90

    (* an equal file name that [read] does not point at, as when they come from two summaries *)
    let write_copied_file = at (copy file) 90

    let in_macro macro_file = {read with macro_file_opt= Some macro_file; macro_line= 3}

    (* pairs of equal location lists that differ only in what they share *)
    let shared_and_copied =
      [ ([read; write_shared_file], [read; write_copied_file])
      ; ([read; read], [read; copy read])
      ; ([in_macro file], [in_macro (copy file)]) ]


    let report locs = IssueAuxData.canonicalize (IssueAuxData.encode locs)

    let%test "the stored encodings of the shared and copied lists differ" =
      List.for_all shared_and_copied ~f:(fun (shared, copied) ->
          not (String.equal (IssueAuxData.encode shared) (IssueAuxData.encode copied)) )


    let%test "the reported encodings of the shared and copied lists are equal" =
      List.for_all shared_and_copied ~f:(fun (shared, copied) ->
          String.equal (report shared) (report copied) )


    let%test "different locations are still reported differently" =
      List.for_all
        [ at file 91
        ; at (SourceFile.create "codetoanalyze/cpp/racerd/protected_cross_tu_base.cpp") 90 ]
        ~f:(fun write ->
          not (String.equal (report [read; write_shared_file]) (report [read; write])) )


    let%test "the reported encoding decodes to the locations" =
      List.for_all
        ( [[read]; []]
        @ List.concat_map shared_and_copied ~f:(fun (shared, copied) -> [shared; copied]) )
        ~f:(fun locs -> List.equal Location.equal locs (IssueAuxData.decode (report locs)))
  end )

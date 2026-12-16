(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
open OUnit2
open DifferentialTestsUtils

let current_report =
  [ create_fake_jsonbug ~hash:"3" ()
  ; create_fake_jsonbug ~hash:"1" ()
  ; create_fake_jsonbug ~hash:"2" ()
  ; create_fake_jsonbug ~hash:"2" ()
  ; create_fake_jsonbug ~hash:"2" () ]


let previous_report =
  [ create_fake_jsonbug ~hash:"1" ()
  ; create_fake_jsonbug ~hash:"4" ()
  ; create_fake_jsonbug ~hash:"1" () ]


let current_costs = []

let previous_costs = []

let current_config_impact = []

let previous_config_impact = []

let diff =
  Differential.issues_of_reports ~current_report ~previous_report ~current_costs ~previous_costs
    ~current_config_impact ~previous_config_impact


(* Sets operations should keep duplicated issues with identical hashes *)
let test_diff_keeps_duplicated_hashes =
  let hashes_expected = 3 in
  let hashes_found =
    List.fold ~init:0
      ~f:(fun acc (i : Jsonbug_t.jsonbug) ->
        if String.equal i.Jsonbug_t.hash "2" then acc + 1 else acc )
      diff.introduced
  in
  let pp_diff fmt (expected, actual) =
    Format.fprintf fmt "Expected %d issues with hash=2 among the introduced, but got %d instead"
      expected actual
  in
  let do_assert _ = assert_equal ~pp_diff hashes_expected hashes_found in
  "test_diff_keeps_duplicated_hashes" >:: do_assert


(* Sets operations to compute introduced, fixed and preexisting issues are correct *)
let test_set_operations =
  let do_assert _ =
    assert_equal
      ~pp_diff:(pp_diff_of_string_list "Hashes of introduced")
      ["2"; "2"; "2"; "3"]
      (sorted_hashes_of_issues diff.introduced) ;
    assert_equal
      ~pp_diff:(pp_diff_of_string_list "Hashes of fixed")
      ["4"]
      (sorted_hashes_of_issues diff.fixed) ;
    assert_equal
      ~pp_diff:(pp_diff_of_string_list "Hashes of preexisting")
      ["1"]
      (sorted_hashes_of_issues diff.preexisting)
  in
  "test_set_operations" >:: do_assert


(* reports of races: [access] holds the end locations of the race, encoded *)
module Race = struct
  (* built from a fresh string each time, so that two such files share nothing in memory *)
  let source_file () =
    SourceFile.create ~check_rel_path:false
      (Bytes.to_string (Bytes.of_string "codetoanalyze/cpp/racerd/protected_methods.cpp"))


  let location file line = {Location.file; line; col= 5; macro_file_opt= None; macro_line= -1}

  (* the encodings of the end locations at [lines]: older versions marshalled them with sharing, so
     the encoding depended on whether the locations shared their source file in memory *)
  let encodings lines =
    let older_encoding end_locs = Base64.encode_exn (Marshal.to_string end_locs []) in
    let file = source_file () in
    let shared_file = List.map lines ~f:(location file) in
    [ older_encoding shared_file
    ; older_encoding (List.map lines ~f:(fun line -> location (source_file ()) line))
    ; Concurrency.IssueAuxData.encode shared_file ]


  let pairs xs = List.concat_map xs ~f:(fun x -> List.map xs ~f:(fun y -> (x, y)))

  let report ?(file = "a/protected_methods.cpp") ?(suppressed = false) access =
    {(create_fake_jsonbug ~hash:"race" ~file ()) with access= Some access; suppressed}
end

(* the differential as [infer reportdiff] filters it by default *)
let reportdiff ?(previous_report = []) ?interesting_paths current_report =
  let open DifferentialFilters.VISIBLE_FOR_TESTING_DO_NOT_USE_DIRECTLY in
  let diff =
    Differential.issues_of_reports ~current_report ~previous_report ~current_costs:[]
      ~previous_costs:[] ~current_config_impact:[] ~previous_config_impact:[]
    |> skip_duplicated_types_on_filenames DifferentialFilters.FileRenamings.empty
  in
  let keep = interesting_paths_filter interesting_paths in
  { diff with
    introduced= keep diff.introduced
  ; fixed= keep diff.fixed
  ; preexisting= keep diff.preexisting }


let assert_files_and_flags ~msg expected (issues : Jsonbug_t.report) =
  let pp (file, suppressed) = if suppressed then file ^ " (suppressed)" else file in
  assert_equal ~msg
    ~printer:(fun l -> String.concat ~sep:"; " (List.map l ~f:pp))
    expected
    (List.map issues ~f:(fun (issue : Jsonbug_t.jsonbug) -> (issue.file, issue.suppressed)))


(* Two reports of one race with the same end locations on one file, one suppressed: the
   differential keeps one, and it is the visible one whatever encodings they carry, even though its
   autofix candidates order it after the other. *)
let test_dedup_keeps_visible_report =
  let do_assert _ =
    List.iter
      (Race.pairs (Race.encodings [56; 57]))
      ~f:(fun (visible, suppressed) ->
        let current_report =
          [ Race.report ~suppressed:true suppressed
          ; {(Race.report visible) with autofix_candidates= Some []} ]
        in
        assert_files_and_flags ~msg:"introduced"
          [("a/protected_methods.cpp", false)]
          (reportdiff current_report).introduced )
  in
  "test_dedup_keeps_visible_report" >:: do_assert


(* Of two equally visible duplicates, the one kept does not depend on their encodings or order. *)
let test_dedup_ignores_encodings =
  let do_assert _ =
    List.iter
      (Race.pairs (Race.encodings [56; 57]))
      ~f:(fun (first, second) ->
        let plain = Race.report first in
        let with_candidates = {(Race.report second) with autofix_candidates= Some []} in
        List.iter
          [[plain; with_candidates]; [with_candidates; plain]]
          ~f:(fun current_report ->
            let kept =
              List.map (reportdiff current_report).introduced ~f:(fun (issue : Jsonbug_t.jsonbug) ->
                  Option.is_some issue.autofix_candidates )
            in
            assert_equal ~msg:"autofix candidates of the introduced reports"
              ~printer:(fun l -> String.concat ~sep:"; " (List.map l ~f:Bool.to_string))
              [false] kept ) )
  in
  "test_dedup_ignores_encodings" >:: do_assert


(* control: reports with different end locations are not duplicates *)
let test_dedup_keeps_different_end_locations =
  let do_assert _ =
    List.iter2_exn
      (Race.encodings [56; 57])
      (Race.encodings [56; 58])
      ~f:(fun one other ->
        assert_files_and_flags ~msg:"introduced"
          [("a/protected_methods.cpp", false); ("a/protected_methods.cpp", false)]
          (reportdiff [Race.report one; Race.report other]).introduced )
  in
  "test_dedup_keeps_different_end_locations" >:: do_assert


(* Duplicates on two files: the report kept is the one preferred so far, even if hidden, so that
   restricting the differential to its file still shows it. *)
let test_dedup_keeps_preference_across_files =
  let do_assert _ =
    List.iter
      (Race.pairs (Race.encodings [56; 57]))
      ~f:(fun (hidden, visible) ->
        let current_report =
          [ Race.report ~file:"a/protected_methods.cpp" ~suppressed:true hidden
          ; Race.report ~file:"z/protected_methods.cpp" visible ]
        in
        let expected = [("a/protected_methods.cpp", true)] in
        assert_files_and_flags ~msg:"introduced" expected (reportdiff current_report).introduced ;
        let interesting_paths =
          [SourceFile.create ~check_abs_path:false "a/protected_methods.cpp"]
        in
        assert_files_and_flags ~msg:"introduced in a/" expected
          (reportdiff ~interesting_paths current_report).introduced )
  in
  "test_dedup_keeps_preference_across_files" >:: do_assert


(* Reports without end locations keep their order, which picks the witness of a pre-existing
   issue: here the visible report of the current pair. *)
let test_dedup_keeps_order_without_end_locations =
  let report ~qualifier ~hash =
    create_fake_jsonbug ~bug_type:"NULLPTR_DEREFERENCE" ~qualifier ~hash ()
  in
  let do_assert _ =
    let current_report =
      [ {(report ~qualifier:"null dereference line 10" ~hash:"npe") with suppressed= true}
      ; report ~qualifier:"null dereference line 20" ~hash:"npe" ]
    in
    let previous_report = [report ~qualifier:"null dereference" ~hash:"previous"] in
    assert_files_and_flags ~msg:"preexisting"
      [("file/at/a/certain/path.java", false)]
      (reportdiff ~previous_report current_report).preexisting
  in
  "test_dedup_keeps_order_without_end_locations" >:: do_assert


(* Reports with different end locations keep their order too, so the witness of a pre-existing
   issue is the same: here the visible report. Without the filter of duplicated types, both reports
   are introduced. *)
let test_dedup_keeps_order_of_different_end_locations =
  let do_assert _ =
    List.iter2_exn
      (Race.encodings [56; 57])
      (Race.encodings [56; 58])
      ~f:(fun one other ->
        let larger, smaller = if String.( > ) one other then (one, other) else (other, one) in
        let visible = Race.report larger in
        let current_report = [visible; Race.report ~suppressed:true smaller] in
        let previous_report = [{visible with hash= "previous"}] in
        let diff = reportdiff ~previous_report current_report in
        assert_files_and_flags ~msg:"introduced" [] diff.introduced ;
        assert_files_and_flags ~msg:"preexisting"
          [("a/protected_methods.cpp", false)]
          diff.preexisting ;
        let unfiltered =
          Differential.issues_of_reports ~current_report ~previous_report ~current_costs:[]
            ~previous_costs:[] ~current_config_impact:[] ~previous_config_impact:[]
        in
        assert_files_and_flags ~msg:"introduced without the filter of duplicated types"
          [("a/protected_methods.cpp", false); ("a/protected_methods.cpp", true)]
          (List.sort unfiltered.introduced
             ~compare:(fun (x : Jsonbug_t.jsonbug) (y : Jsonbug_t.jsonbug) ->
               Bool.compare x.suppressed y.suppressed ) ) )
  in
  "test_dedup_keeps_order_of_different_end_locations" >:: do_assert


let tests =
  "differential_suite"
  >::: [ test_diff_keeps_duplicated_hashes
       ; test_set_operations
       ; test_dedup_keeps_visible_report
       ; test_dedup_ignores_encodings
       ; test_dedup_keeps_different_end_locations
       ; test_dedup_keeps_preference_across_files
       ; test_dedup_keeps_order_without_end_locations
       ; test_dedup_keeps_order_of_different_end_locations ]

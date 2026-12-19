(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
open OUnit2
module IssueAuxData = Concurrency.IssueAuxData

(* built from a fresh string each time, so that two equal source files share nothing in memory *)
let source_file () =
  let path = "codetoanalyze/cpp/racerd/protected_methods.cpp" in
  SourceFile.create ~check_rel_path:false (Bytes.to_string (Bytes.of_string path))


let location file line = {Location.file; line; col= 5; macro_file_opt= None; macro_line= -1}

let shared_file_encodes_like_copies _ =
  let file = source_file () in
  let shared = [location file 56; location file 57] in
  let copies = [location (source_file ()) 56; location (source_file ()) 57] in
  assert_equal ~printer:Fn.id (IssueAuxData.encode copies) (IssueAuxData.encode shared)


let decode_inverts_encode _ =
  let file = source_file () in
  let locations = [location file 56; location file 57] in
  let decoded = IssueAuxData.decode (IssueAuxData.encode locations) in
  assert_bool "decoded locations differ" (List.equal Location.equal locations decoded)


let different_locations_encode_differently _ =
  let file = source_file () in
  assert_bool "two different end locations got the same encoding"
    (not
       (String.equal
          (IssueAuxData.encode [location file 56; location file 57])
          (IssueAuxData.encode [location file 56; location file 58]) ) )


let tests =
  "issue_aux_data_suite"
  >::: [ "shared_file_encodes_like_copies" >:: shared_file_encodes_like_copies
       ; "decode_inverts_encode" >:: decode_inverts_encode
       ; "different_locations_encode_differently" >:: different_locations_encode_differently ]

(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
open OUnit2

let caller = Procname.from_string_c_fun "caller"

let record name = Dependencies.record_pname_dep Dependencies.Other (Procname.from_string_c_fun name)

(** the procedures [f] makes [caller] depend on *)
let recorded_by f =
  DLS.set Dependencies.currently_under_analysis (Some caller) ;
  let deps = Dependencies.reset caller in
  f () ;
  let recorded = (Dependencies.freeze caller deps).other_proc_names in
  Dependencies.clear () ;
  List.map recorded ~f:Procname.to_string |> List.sort ~compare:String.compare


let pp_names = String.concat ~sep:", "

let without_recording_test _ =
  let recorded =
    recorded_by (fun () ->
        record "before" ;
        let result =
          Dependencies.without_recording ~f:(fun () ->
              record "inside" ;
              42 )
        in
        assert_equal ~printer:Int.to_string 42 result ;
        record "after" )
  in
  assert_equal ~printer:pp_names ["after"; "before"] recorded


let without_recording_exception_test _ =
  let recorded =
    recorded_by (fun () ->
        ( try
            Dependencies.without_recording ~f:(fun () ->
                record "inside" ;
                raise Stdlib.Exit )
          with Stdlib.Exit -> () ) ;
        record "after" )
  in
  assert_equal ~printer:pp_names ["after"] recorded


let tests =
  "dependencies_suite"
  >::: [ "without_recording" >:: without_recording_test
       ; "without_recording_exception" >:: without_recording_exception_test ]

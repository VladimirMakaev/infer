(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
open OUnit2

(** fork a process that exits with [Stdlib.exit (f ())] and return its exit status *)
let exit_status_of_child ~f =
  Out_channel.flush stdout ;
  Out_channel.flush stderr ;
  match IUnix.fork () with
  | `In_the_child ->
      let code = try f () with _ -> 2 in
      Stdlib.exit code
  | `In_the_parent pid ->
      IUnix.waitpid pid


let unlink_file_on_exit_test _ =
  skip_if (not Config.unix_fork) "fork(2) without exec is unsafe on this platform" ;
  let file = IFilename.temp_file "unlink_file_on_exit" "" in
  let status, file_left =
    protect
      ~finally:(fun () -> try Unix.unlink file with Unix.Unix_error _ -> ())
      ~f:(fun () ->
        let status =
          exit_status_of_child ~f:(fun () ->
              Utils.unlink_file_on_exit file ;
              (* a process forked after the registration exits first and must not delete it *)
              let forked_status = exit_status_of_child ~f:(fun () -> 0) in
              if Result.is_ok forked_status && ISys.file_exists file then 0 else 1 )
        in
        (status, ISys.file_exists file) )
  in
  assert_bool "a forked process deleted the file" (Result.is_ok status) ;
  assert_bool "the registering process exited without deleting the file" (not file_left)


let tests = "utils_suite" >::: ["unlink_file_on_exit" >:: unlink_file_on_exit_test]

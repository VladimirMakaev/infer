(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd

let%expect_test "nested_timeout_keeps_the_caller_going" =
  (* a callee times out under its caller's timer, as an on-demand analysis would; its state is
     reachable from the callee's frame only, so the timeout makes it garbage *)
  let state = Stdlib.Weak.create 1 in
  let alive_when_handled = ref false in
  let caller_result =
    Timer.time Preanalysis
      ~on_timeout:(fun _span -> "the caller timed out")
      ~f:(fun () ->
        let callee_result =
          Timer.time Preanalysis
            ~f:(fun () ->
              let built = Array.init 100_000 ~f:Int.to_string in
              Stdlib.Weak.set state 0 (Some built) ;
              raise (Timer.Timeout (Float.of_int (Array.length built))) )
            ~on_timeout:(fun _span ->
              alive_when_handled := Stdlib.Weak.check state 0 ;
              "the callee timed out" )
        in
        "went on after " ^ callee_result )
  in
  Fmt.pr "%s; callee state alive in its timeout handler: %b" caller_result !alive_when_handled ;
  [%expect
    {| went on after the callee timed out; callee state alive in its timeout handler: true |}] ;
  (* the end of the task *)
  Timer.reclaim_after_timeout () ;
  Fmt.pr "collected after the task: %b" (not (Stdlib.Weak.check state 0)) ;
  [%expect {| collected after the task: true |}] ;
  let major_collections () = (Stdlib.Gc.quick_stat ()).major_collections in
  let before = major_collections () in
  Timer.reclaim_after_timeout () ;
  Fmt.pr "collections without a new timeout: %d" (major_collections () - before) ;
  [%expect {| collections without a new timeout: 0 |}]

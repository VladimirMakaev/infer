(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
module F = Format

type outcome = Completed | Stopped

let pp_outcome fmt outcome =
  F.pp_print_string fmt (match outcome with Completed -> "completed" | Stopped -> "stopped")


(** run [f] as a run of [timeable] under [timeout] seconds: [Stopped] if its budget or the wall
    clock stopped it *)
let run ?(timeout = 1.) timeable ~f =
  Timer.time ~timeout timeable
    ~on_timeout:(fun _ -> Stopped)
    ~f:(fun () ->
      f () ;
      Completed )


let show what outcome = F.printf "%s: %a@." what pp_outcome outcome

let charge_and_check work n =
  Timer.charge work n ;
  Timer.check_timeout ()


let joins n =
  for _ = 1 to n do
    Timer.charge_bo_interval_join ()
  done


let pulse = Timeable.Checker Checker.Pulse

let bo_analysis = Timeable.Checker Checker.BufferOverrunAnalysis

let bo_checker = Timeable.Checker Checker.BufferOverrunChecker

let%expect_test "under a 1 s timeout, Pulse may do 231,002.24 units of work" =
  let charge what work n = show what (run pulse ~f:(fun () -> charge_and_check work n)) in
  charge "231,002 instructions on a disjunct" Timer.DisjunctInstr 231_002 ;
  charge "231,003 instructions on a disjunct" Timer.DisjunctInstr 231_003 ;
  charge "231,002 instructions" Timer.Instr 231_002 ;
  charge "231,003 instructions" Timer.Instr 231_003 ;
  charge "23,100 pre/post pairs, 10 units each" Timer.CalleePrePost 23_100 ;
  charge "23,101 pre/post pairs" Timer.CalleePrePost 23_101 ;
  charge "46,200,448 state addresses, 0.005 units each" Timer.PulseStateAddress 46_200_448 ;
  charge "46,200,449 state addresses" Timer.PulseStateAddress 46_200_449 ;
  charge "77,000 callee post addresses, 3 units each" Timer.PulseCalleePostAddress 77_000 ;
  charge "77,001 callee post addresses" Timer.PulseCalleePostAddress 77_001 ;
  charge "10^9 interval joins, not Pulse's work" Timer.BoIntervalJoin 1_000_000_000 ;
  [%expect
    {|
    231,002 instructions on a disjunct: completed
    231,003 instructions on a disjunct: stopped
    231,002 instructions: completed
    231,003 instructions: stopped
    23,100 pre/post pairs, 10 units each: completed
    23,101 pre/post pairs: stopped
    46,200,448 state addresses, 0.005 units each: completed
    46,200,449 state addresses: stopped
    77,000 callee post addresses, 3 units each: completed
    77,001 callee post addresses: stopped
    10^9 interval joins, not Pulse's work: completed
    work budget of 231002 units exhausted
    work budget of 231002 units exhausted
    work budget of 231002 units exhausted
    work budget of 231002 units exhausted
    work budget of 231002 units exhausted
    |}]


let%expect_test "the buffer-overrun analysis may do 2.12e7 units per second" =
  let charge what work n = show what (run bo_analysis ~f:(fun () -> charge_and_check work n)) in
  charge "16,307 instructions, 1300 units each" Timer.Instr 16_307 ;
  charge "16,308 instructions" Timer.Instr 16_308 ;
  charge "16,307 callee locations, 1300 units each" Timer.BoCalleeLocation 16_307 ;
  charge "16,308 callee locations" Timer.BoCalleeLocation 16_308 ;
  charge "21,200,000 interval joins" Timer.BoIntervalJoin 21_200_000 ;
  charge "21,200,001 interval joins" Timer.BoIntervalJoin 21_200_001 ;
  charge "10^9 proof obligation comparisons, not the analysis' work" Timer.BoConditionComparison
    1_000_000_000 ;
  [%expect
    {|
    16,307 instructions, 1300 units each: completed
    16,308 instructions: stopped
    16,307 callee locations, 1300 units each: completed
    16,308 callee locations: stopped
    21,200,000 interval joins: completed
    21,200,001 interval joins: stopped
    10^9 proof obligation comparisons, not the analysis' work: completed
    work budget of 21200000 units exhausted
    work budget of 21200000 units exhausted
    work budget of 21200000 units exhausted
    |}]


let%expect_test "the buffer-overrun checker pass may do 3.66e6 units per second" =
  let charge what work n = show what (run bo_checker ~f:(fun () -> charge_and_check work n)) in
  charge "3,660,000 proof obligation comparisons" Timer.BoConditionComparison 3_660_000 ;
  charge "3,660,001 proof obligation comparisons" Timer.BoConditionComparison 3_660_001 ;
  charge "36,600,000 interval joins, 0.1 units each" Timer.BoIntervalJoin 36_600_000 ;
  charge "36,600,001 interval joins" Timer.BoIntervalJoin 36_600_001 ;
  charge "10^9 instructions, not the checker pass' work" Timer.Instr 1_000_000_000 ;
  [%expect
    {|
    3,660,000 proof obligation comparisons: completed
    3,660,001 proof obligation comparisons: stopped
    36,600,000 interval joins, 0.1 units each: completed
    36,600,001 interval joins: stopped
    10^9 instructions, not the checker pass' work: completed
    work budget of 3660000 units exhausted
    work budget of 3660000 units exhausted
    |}]


let%expect_test "no budget for other checkers, without a timeout, or outside of a run" =
  let charged_then_checked () =
    let charging = Timer.is_charging () in
    charge_and_check Timer.DisjunctInstr 1_000_000_000 ;
    charge_and_check Timer.Instr 1_000_000_000 ;
    F.printf "has a budget: %b@." charging
  in
  show "liveness" (run (Timeable.Checker Checker.Liveness) ~f:charged_then_checked) ;
  (* unit tests run with no --timeout *)
  show "pulse without a timeout"
    (Timer.time pulse
       ~on_timeout:(fun _ -> Stopped)
       ~f:(fun () ->
         charged_then_checked () ;
         Completed ) ) ;
  charged_then_checked () ;
  let called = ref false in
  ignore
    (run (Timeable.Checker Checker.Liveness) ~f:(fun () ->
         for _ = 1 to 100 do
           Timer.charge_sampled Timer.PulseStateAddress (fun () ->
               called := true ;
               0 )
         done ) ) ;
  Timer.charge_sampled Timer.PulseStateAddress (fun () ->
      called := true ;
      0 ) ;
  F.printf "sampled charges counted without a budget: %b@." !called ;
  [%expect
    {|
    has a budget: false
    liveness: completed
    has a budget: false
    pulse without a timeout: completed
    has a budget: false
    sampled charges counted without a budget: false |}]


let%expect_test
    "a timeout too large to count up to, not positive or not a number keeps the wall clock alone" =
  let has_budget what timeable timeout =
    let budget = Timer.time ~timeout timeable ~on_timeout:(fun _ -> false) ~f:Timer.is_charging in
    F.printf "%s: budget %b@." what budget
  in
  has_budget "pulse, timeout 1e9" pulse 1e9 ;
  has_budget "pulse, timeout 1e10" pulse 1e10 ;
  has_budget "buffer-overrun analysis, timeout 1e8" bo_analysis 1e8 ;
  has_budget "buffer-overrun analysis, timeout 3e8" bo_analysis 3e8 ;
  has_budget "buffer-overrun checker pass, timeout 1e8" bo_checker 1e8 ;
  has_budget "buffer-overrun checker pass, timeout 1e9" bo_checker 1e9 ;
  has_budget "pulse, timeout inf" pulse Float.infinity ;
  has_budget "pulse, timeout -inf" pulse Float.neg_infinity ;
  has_budget "pulse, timeout nan" pulse Float.nan ;
  has_budget "pulse, timeout 0" pulse 0. ;
  has_budget "pulse, timeout -1" pulse (-1.) ;
  let lots () = charge_and_check Timer.DisjunctInstr 1_000_000_000 in
  show "pulse, timeout inf, lots of work" (run ~timeout:Float.infinity pulse ~f:lots) ;
  show "pulse, timeout nan, lots of work" (run ~timeout:Float.nan pulse ~f:lots) ;
  show "pulse, timeout -1, no work" (run ~timeout:(-1.) pulse ~f:Timer.check_timeout) ;
  (* the outer run keeps its budget across them *)
  show "pulse, after such nested runs"
    (run pulse ~f:(fun () ->
         charge_and_check Timer.DisjunctInstr 231_000 ;
         ignore (run ~timeout:Float.nan bo_analysis ~f:lots) ;
         ignore (run ~timeout:Float.infinity pulse ~f:lots) ;
         charge_and_check Timer.DisjunctInstr 3 ) ) ;
  [%expect
    {|
    pulse, timeout 1e9: budget true
    pulse, timeout 1e10: budget false
    buffer-overrun analysis, timeout 1e8: budget true
    buffer-overrun analysis, timeout 3e8: budget false
    buffer-overrun checker pass, timeout 1e8: budget true
    buffer-overrun checker pass, timeout 1e9: budget false
    pulse, timeout inf: budget false
    pulse, timeout -inf: budget false
    pulse, timeout nan: budget false
    pulse, timeout 0: budget false
    pulse, timeout -1: budget false
    pulse, timeout inf, lots of work: completed
    pulse, timeout nan, lots of work: completed
    pulse, timeout -1, no work: stopped
    pulse, after such nested runs: stopped
    work budget of 231002 units exhausted
    |}]


let%expect_test
    "each run has its own budget, and a nested run, like the on-demand analysis of a callee, is \
     not charged to the outer one" =
  show "outer run, 150,000 + 1 units around a nested run"
    (run pulse ~f:(fun () ->
         charge_and_check Timer.DisjunctInstr 150_000 ;
         show "nested run, 150,000 units"
           (run pulse ~f:(fun () -> charge_and_check Timer.DisjunctInstr 150_000)) ;
         charge_and_check Timer.DisjunctInstr 1 ) ) ;
  show "next run, 150,000 units"
    (run pulse ~f:(fun () -> charge_and_check Timer.DisjunctInstr 150_000)) ;
  [%expect
    {|
    nested run, 150,000 units: completed
    outer run, 150,000 + 1 units around a nested run: completed
    next run, 150,000 units: completed |}]


let%expect_test "one sampled charge in 16 is counted, always the same ones, and charged 16 times" =
  let counted_calls () =
    let counted = ref 0 in
    ignore
      (run pulse ~f:(fun () ->
           for _ = 1 to 16_000 do
             Timer.charge_sampled Timer.PulseStateAddress (fun () ->
                 incr counted ;
                 0 )
           done ) ) ;
    !counted
  in
  let first = counted_calls () in
  F.printf "counted of 16,000: %d, then %d@." first (counted_calls ()) ;
  (* the first call of a run is counted and the next 12 are not; 16 x 2,887,528 state addresses of
     0.005 units each make 231,002.24 units *)
  let first_counted n =
    run pulse ~f:(fun () ->
        Timer.charge_sampled Timer.PulseStateAddress (fun () -> n) ;
        for _ = 1 to 12 do
          Timer.charge_sampled Timer.PulseStateAddress (fun () -> 1_000_000_000)
        done ;
        Timer.check_timeout () )
  in
  show "first call counting 2,887,528" (first_counted 2_887_528) ;
  show "first call counting 2,887,529" (first_counted 2_887_529) ;
  [%expect
    {|
    counted of 16,000: 1001, then 1001
    first call counting 2,887,528: completed
    first call counting 2,887,529: stopped
    work budget of 231002 units exhausted
    |}]


let%expect_test "interval joins are charged at the next check, to the run that made them" =
  (* 16,307 instructions leave room for 900 joins *)
  let with_joins what f =
    show what
      (run bo_analysis ~f:(fun () ->
           Timer.charge Timer.Instr 16_307 ;
           f () ;
           Timer.check_timeout () ) )
  in
  with_joins "900 joins" (fun () -> joins 900) ;
  with_joins "901 joins" (fun () -> joins 901) ;
  with_joins "901 joins, then a nested run" (fun () ->
      joins 901 ;
      show "nested run" (run bo_analysis ~f:Timer.check_timeout) ) ;
  with_joins "a nested run making 901 joins" (fun () ->
      show "nested run" (run bo_analysis ~f:(fun () -> joins 901)) ) ;
  with_joins "901 joins, then suspended and resumed" (fun () ->
      joins 901 ;
      Timer.resume (Timer.suspend ()) ) ;
  with_joins "1,000 joins while suspended" (fun () ->
      let state = Timer.suspend () in
      joins 1000 ;
      Timer.resume state ) ;
  [%expect
    {|
    900 joins: completed
    901 joins: stopped
    nested run: completed
    901 joins, then a nested run: stopped
    nested run: completed
    a nested run making 901 joins: completed
    901 joins, then suspended and resumed: stopped
    1,000 joins while suspended: completed
    work budget of 21200000 units exhausted
    work budget of 21200000 units exhausted
    work budget of 21200000 units exhausted
    |}]

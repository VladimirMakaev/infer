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

let%expect_test "under a 1 s timeout, Pulse may do 1.4 million + 231,002.24 units of work" =
  let charge what work n = show what (run pulse ~f:(fun () -> charge_and_check work n)) in
  charge "1,631,002 instructions on a disjunct" Timer.DisjunctInstr 1_631_002 ;
  charge "1,631,003 instructions on a disjunct" Timer.DisjunctInstr 1_631_003 ;
  charge "1,631,002 instructions" Timer.Instr 1_631_002 ;
  charge "1,631,003 instructions" Timer.Instr 1_631_003 ;
  charge "163,100 pre/post pairs, 10 units each" Timer.CalleePrePost 163_100 ;
  charge "163,101 pre/post pairs" Timer.CalleePrePost 163_101 ;
  charge "326,200,448 state addresses, 0.005 units each" Timer.PulseStateAddress 326_200_448 ;
  charge "326,200,449 state addresses" Timer.PulseStateAddress 326_200_449 ;
  charge "543,667 callee post addresses, 3 units each" Timer.PulseCalleePostAddress 543_667 ;
  charge "543,668 callee post addresses" Timer.PulseCalleePostAddress 543_668 ;
  charge "10^9 interval joins, not Pulse's work" Timer.BoIntervalJoin 1_000_000_000 ;
  [%expect
    {|
    1,631,002 instructions on a disjunct: completed
    1,631,003 instructions on a disjunct: stopped
    1,631,002 instructions: completed
    1,631,003 instructions: stopped
    163,100 pre/post pairs, 10 units each: completed
    163,101 pre/post pairs: stopped
    326,200,448 state addresses, 0.005 units each: completed
    326,200,449 state addresses: stopped
    543,667 callee post addresses, 3 units each: completed
    543,668 callee post addresses: stopped
    10^9 interval joins, not Pulse's work: completed
    work budget of 1631002 units exhausted
    work budget of 1631002 units exhausted
    work budget of 1631002 units exhausted
    work budget of 1631002 units exhausted
    work budget of 1631002 units exhausted
    |}]


let%expect_test "a small timeout keeps the fixed part of the budget" =
  let charge what timeout n =
    show what (run ~timeout pulse ~f:(fun () -> charge_and_check Timer.Instr n))
  in
  charge "1 ms: 1,400,231 instructions" 0.001 1_400_231 ;
  charge "1 ms: 1,400,232 instructions" 0.001 1_400_232 ;
  let charge what timeout n =
    show what (run ~timeout bo_analysis ~f:(fun () -> charge_and_check Timer.Instr n))
  in
  (* the buffer-overrun analysis needs almost no fixed part: 100 + 400,000 units, 20 per instruction *)
  charge "buffer-overrun, 25 ms: 20,005 instructions" 0.025 20_005 ;
  charge "buffer-overrun, 25 ms: 20,006 instructions" 0.025 20_006 ;
  [%expect
    {|
    1 ms: 1,400,231 instructions: completed
    1 ms: 1,400,232 instructions: stopped
    buffer-overrun, 25 ms: 20,005 instructions: completed
    buffer-overrun, 25 ms: 20,006 instructions: stopped
    work budget of 1400231 units exhausted
    work budget of 400100 units exhausted
    |}]


let%expect_test "the buffer-overrun analysis may do 100 + 1.6e7 units per second" =
  let charge what work n = show what (run bo_analysis ~f:(fun () -> charge_and_check work n)) in
  charge "800,005 instructions, 20 units each" Timer.Instr 800_005 ;
  charge "800,006 instructions" Timer.Instr 800_006 ;
  charge "160,001 callee locations, 100 units each" Timer.BoCalleeLocation 160_001 ;
  charge "160,002 callee locations" Timer.BoCalleeLocation 160_002 ;
  charge "16,000,100 interval joins" Timer.BoIntervalJoin 16_000_100 ;
  charge "16,000,101 interval joins" Timer.BoIntervalJoin 16_000_101 ;
  charge "10^9 proof obligation comparisons, not the analysis' work" Timer.BoConditionComparison
    1_000_000_000 ;
  [%expect
    {|
    800,005 instructions, 20 units each: completed
    800,006 instructions: stopped
    160,001 callee locations, 100 units each: completed
    160,002 callee locations: stopped
    16,000,100 interval joins: completed
    16,000,101 interval joins: stopped
    10^9 proof obligation comparisons, not the analysis' work: completed
    work budget of 16000100 units exhausted
    work budget of 16000100 units exhausted
    work budget of 16000100 units exhausted
    |}]


let%expect_test "the buffer-overrun checker pass may do 39,000 + 3.66e6 units per second" =
  let charge what work n = show what (run bo_checker ~f:(fun () -> charge_and_check work n)) in
  charge "3,699,000 proof obligation comparisons" Timer.BoConditionComparison 3_699_000 ;
  charge "3,699,001 proof obligation comparisons" Timer.BoConditionComparison 3_699_001 ;
  charge "36,990,000 interval joins, 0.1 units each" Timer.BoIntervalJoin 36_990_000 ;
  charge "36,990,001 interval joins" Timer.BoIntervalJoin 36_990_001 ;
  charge "10^9 instructions, not the checker pass' work" Timer.Instr 1_000_000_000 ;
  [%expect
    {|
    3,699,000 proof obligation comparisons: completed
    3,699,001 proof obligation comparisons: stopped
    36,990,000 interval joins, 0.1 units each: completed
    36,990,001 interval joins: stopped
    10^9 instructions, not the checker pass' work: completed
    work budget of 3699000 units exhausted
    work budget of 3699000 units exhausted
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
         charge_and_check Timer.DisjunctInstr 1_631_000 ;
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
    work budget of 1631002 units exhausted
    |}]


let%expect_test
    "each run has its own budget, and a nested run, like the on-demand analysis of a callee, is \
     not charged to the outer one" =
  show "outer run, 1,000,000 + 1 units around a nested run"
    (run pulse ~f:(fun () ->
         charge_and_check Timer.DisjunctInstr 1_000_000 ;
         show "nested run, 1,000,000 units"
           (run pulse ~f:(fun () -> charge_and_check Timer.DisjunctInstr 1_000_000)) ;
         charge_and_check Timer.DisjunctInstr 1 ) ) ;
  show "next run, 1,000,000 units"
    (run pulse ~f:(fun () -> charge_and_check Timer.DisjunctInstr 1_000_000)) ;
  [%expect
    {|
    nested run, 1,000,000 units: completed
    outer run, 1,000,000 + 1 units around a nested run: completed
    next run, 1,000,000 units: completed |}]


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
  (* the first call of a run is counted and the next 12 are not; 16 x 20,387,528 state addresses of
     0.005 units each make 1,631,002.24 units *)
  let first_counted n =
    run pulse ~f:(fun () ->
        Timer.charge_sampled Timer.PulseStateAddress (fun () -> n) ;
        for _ = 1 to 12 do
          Timer.charge_sampled Timer.PulseStateAddress (fun () -> 1_000_000_000)
        done ;
        Timer.check_timeout () )
  in
  show "first call counting 20,387,528" (first_counted 20_387_528) ;
  show "first call counting 20,387,529" (first_counted 20_387_529) ;
  [%expect
    {|
    counted of 16,000: 1001, then 1001
    first call counting 20,387,528: completed
    first call counting 20,387,529: stopped
    work budget of 1631002 units exhausted
    |}]


let%expect_test "interval joins are charged at the next check, to the run that made them" =
  (* 159,992 callee locations leave room for 900 joins *)
  let with_joins what f =
    show what
      (run bo_analysis ~f:(fun () ->
           Timer.charge Timer.BoCalleeLocation 159_992 ;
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
    work budget of 16000100 units exhausted
    work budget of 16000100 units exhausted
    work budget of 16000100 units exhausted
    |}]

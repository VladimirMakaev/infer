(*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open! IStd
module L = Logging

exception Timeout of float

exception TotalTimeout of float

type work =
  | DisjunctInstr
  | Instr
  | CalleePrePost
  | PulseStateAddress
  | PulseCalleePostAddress
  | BoIntervalJoin
  | BoCalleeLocation
  | BoConditionComparison

let work_index = function
  | DisjunctInstr ->
      0
  | Instr ->
      1
  | CalleePrePost ->
      2
  | PulseStateAddress ->
      3
  | PulseCalleePostAddress ->
      4
  | BoIntervalJoin ->
      5
  | BoCalleeLocation ->
      6
  | BoConditionComparison ->
      7


(** The budget of one run, in thousandths of a unit so that every weight is an integer. *)
type budget =
  { weights: int array  (** indexed by [work_index] *)
  ; limit: int
  ; mutable spent: int
  ; mutable draws: int  (** calls to [charge_sampled] so far *) }

(** The weights and units per second of [--timeout] come from replaying the procedures that hit the
    120 s timeout on production machines, with the slowest-rate runs of open-source and internal C
    and C++ code beside them. A unit costs about the same time whatever the procedure, so the budget
    of every run is set by its timeout: no procedure seen to complete within [T] on the fastest
    machines exhausts it, and the slowest-rate ones exhaust it in under [8 x T]. *)
let budget_of =
  (* disjunct x instruction + instruction + 10 x pre/post + 0.005 x state + 3 x callee post *)
  let pulse_weights = [|1000; 1000; 10_000; 5; 3000; 0; 0; 0|] in
  (* interval joins + 1300 x (instruction + callee location) *)
  let bo_analysis_weights = [|0; 1_300_000; 0; 0; 0; 1000; 1_300_000; 0|] in
  (* proof obligation comparisons + 0.1 x interval joins *)
  let bo_checker_weights = [|0; 0; 0; 0; 0; 100; 0; 1000|] in
  (* past this limit the sum of the charges could overflow before it is checked *)
  let max_limit = Float.of_int (Int.max_value / 2) in
  fun (timeable : Timeable.t) ~timeout ->
    let mk ~units_per_s weights =
      let limit = units_per_s *. timeout *. 1000. in
      (* a timeout that is not a number, not positive or too large to count up to keeps the wall
         clock alone, as before *)
      if Float.(is_nan limit || limit <= 0. || limit > max_limit) then None
      else Some {weights; limit= Float.iround_up_exn limit; spent= 0; draws= 0}
    in
    match timeable with
    | Checker Pulse ->
        mk ~units_per_s:(27_720_269. /. 120.) pulse_weights
    | Checker BufferOverrunAnalysis ->
        mk ~units_per_s:2.12e7 bo_analysis_weights
    | Checker BufferOverrunChecker ->
        mk ~units_per_s:3.66e6 bo_checker_weights
    | Checker _ | Preanalysis ->
        None


(** how much longer than [--timeout] a run with a budget may last on the wall clock *)
let backstop_factor = 8.

(** The limits of the current run: its wall-clock limit in seconds, and its budget if it has one. *)
type limits = {wall_s: float; budget: budget option}

let limits = DLS.new_key (fun () -> None)

let charge work n =
  match DLS.get limits with
  | Some {budget= Some b} ->
      b.spent <- b.spent + (b.weights.(work_index work) * n)
  | Some {budget= None} | None ->
      ()


let is_charging () =
  match DLS.get limits with Some {budget= Some _} -> true | Some {budget= None} | None -> false


(** one call in [2^sample_rate_log2] to [charge_sampled] is counted *)
let sample_rate_log2 = 4

(** (sqrt 5 - 1) / 2 x 2^63, wrapped into an OCaml int: multiplying the draw number by it and
    keeping the top bits (Fibonacci hashing) picks one draw in 16 with gaps of 8 to 21 and no
    period, so the choice cannot line up with the number of disjuncts or of instructions *)
let fibonacci = -3523014627193176565

let charge_sampled work count =
  match DLS.get limits with
  | Some {budget= Some b} ->
      let draw = b.draws in
      b.draws <- draw + 1 ;
      if Int.equal ((draw * fibonacci) lsr (Int.num_bits - sample_rate_log2)) 0 then
        b.spent <- b.spent + (b.weights.(work_index work) * (count () lsl sample_rate_log2))
  | Some {budget= None} | None ->
      ()


(** Interval joins are by far the most frequent work charged, so they are not charged one by one to
    the budget of the run: each domain counts them in its own cell, by domain index, and the count
    is charged at the next check of the run and whenever the run is suspended or ends. The cells are
    8 words apart, so that no two domains write to the same cache line, and there is one for each of
    the at most 4096 domains of the OCaml runtime ([Max_domains_max]). *)
let pending_joins = Array.create ~len:(4096 lsl 3) 0

let charge_bo_interval_join () =
  let slot = Stdlib.Domain.self_index () lsl 3 in
  pending_joins.(slot) <- pending_joins.(slot) + 1


let charge_pending_joins () =
  let slot = Stdlib.Domain.self_index () lsl 3 in
  let n = pending_joins.(slot) in
  if n > 0 then (
    pending_joins.(slot) <- 0 ;
    charge BoIntervalJoin n )


let discard_pending_joins () = pending_joins.(Stdlib.Domain.self_index () lsl 3) <- 0

type timer =
  { last_start_time: Mtime.t (* Last time the timer was started *)
  ; previous_time_spent: Mtime.span (* Duration already recorded before last start *) }

type state = Mtime.span option * limits option

let timer = DLS.new_key (fun () -> None)

let now () = Mtime_clock.now ()

let start () = DLS.set timer (Some {last_start_time= now (); previous_time_spent= Mtime.Span.zero})

let time_since {last_start_time; previous_time_spent} =
  Mtime.Span.add previous_time_spent (Mtime.span (now ()) last_start_time)


let suspend () : state =
  charge_pending_joins () ;
  let current_timer = DLS.get timer in
  DLS.set timer None ;
  let current_limits = DLS.get limits in
  DLS.set limits None ;
  (Option.map current_timer ~f:time_since, current_limits)


let resume ((t, l) : state) =
  (* joins made while suspended belong to no run *)
  discard_pending_joins () ;
  Option.map t ~f:(fun previous_time_spent -> {last_start_time= now (); previous_time_spent})
  |> DLS.set timer ;
  DLS.set limits l


let get () =
  match DLS.get timer with
  | None ->
      L.die InternalError "trying to get the value of the timer but no timer is active"
  | Some start_time ->
      Float.(Mtime.Span.to_float_ns (time_since start_time) / 1_000_000_000.0)


(** When a total budget is configured, the instant the current unit of work started. Unlike [timer]
    it is never suspended, so it keeps running across the on-demand analyses of the callees, which
    is the whole point: [timer] gives each of those a fresh budget of its own. *)
let total_start = DLS.new_key (fun () -> None)

let check_total_timeout total_timeout =
  Option.iter (DLS.get total_start) ~f:(fun start ->
      let span = Float.(Mtime.Span.to_float_ns (Mtime.span (now ()) start) / 1_000_000_000.0) in
      if Float.(span >. total_timeout) then raise (TotalTimeout span) )


let check_timeout () =
  Option.iter ~f:check_total_timeout Config.timeout_total ;
  charge_pending_joins () ;
  Option.iter (DLS.get limits) ~f:(fun {wall_s; budget} ->
      ( match budget with
      | Some {limit; spent} when spent > limit ->
          Stats.incr_budget_exhaustions () ;
          (* no time in this message: the same work exhausts the budget every time *)
          L.debug Analysis Quiet "work budget of %d units exhausted@\n" (limit / 1000) ;
          raise (Timeout (get ()))
      | Some _ | None ->
          () ) ;
      let span = get () in
      if Float.(span >. wall_s) then (
        Stats.incr_timeouts () ;
        raise (Timeout span) ) )


let with_total_budget ~on_timeout ~f =
  if Option.is_none Config.timeout_total then f ()
  else
    let previous = DLS.get total_start in
    DLS.set total_start (Some (now ())) ;
    Exn.protect
      ~f:(fun () -> try f () with TotalTimeout span -> on_timeout span)
      ~finally:(fun () -> DLS.set total_start previous)


let time ?timeout timeable ~on_timeout ~f =
  let timeout = match timeout with Some _ -> timeout | None -> Config.timeout in
  let run_limits =
    Option.map timeout ~f:(fun timeout ->
        let budget = budget_of timeable ~timeout in
        let wall_s = if Option.is_some budget then backstop_factor *. timeout else timeout in
        {wall_s; budget} )
  in
  let state = suspend () in
  start () ;
  DLS.set limits run_limits ;
  let result =
    Exn.protect
      ~f:(fun () -> try f () with Timeout span -> on_timeout span)
      ~finally:(fun () ->
        charge_pending_joins () ;
        Stats.add_timing timeable (get ()) ;
        resume state )
  in
  result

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

type timer =
  { last_start_time: Mtime.t (* Last time the timer was started *)
  ; previous_time_spent: Mtime.span (* Duration already recorded before last start *) }

(** Measurement only: the work steps a deterministic budget would charge, counted at the
    [check_timeout] sites and carried across on-demand callee analyses exactly like [timer]. They
    are recorded, never enforced. *)
type step_kind =
  | DisjunctInstr
  | Instr
  | CalleePrePost
  | BoMemLocs  (** InferBO candidate: abstract locations in the memory after a transfer *)
  | BoCalleeLocs  (** InferBO candidate: callee locations copied by a summary instantiation *)

type counters =
  { mutable n_disjunct_instr: int
  ; mutable n_instr: int
  ; mutable n_callee_pre_post: int
  ; mutable n_bo_mem_locs: int
  ; mutable n_bo_callee_locs: int
  ; mutable cpu_before: float  (** process CPU seconds counted before the last (re)start *)
  ; mutable cpu_start: float
  ; mutable words_before: float  (** minor-heap words allocated before the last (re)start *)
  ; mutable words_start: float }

type steps =
  { disjunct_instr: int
  ; instr: int
  ; callee_pre_post: int
  ; bo_mem_locs: int
  ; bo_callee_locs: int
  ; wall_s: float
  ; cpu_s: float
  ; minor_words: float
  ; outcome: string }

(** CPU time and allocation are sampled only when the steps are recorded, so that a build that only
    counts costs what an enforced budget would. Read once at module initialisation: a [lazy] forced
    concurrently by two domains raises. *)
let sample_resources = Option.is_some (Sys.getenv "M1_STEPS_DIR")

let cpu_now () =
  let t = Unix.times () in
  t.tms_utime +. t.tms_stime


let words_now () = Stdlib.Gc.minor_words ()

let counters = DLS.new_key (fun () -> None)

let count_steps kind n =
  match DLS.get counters with
  | None ->
      ()
  | Some (c : counters) -> (
    match kind with
    | DisjunctInstr ->
        c.n_disjunct_instr <- c.n_disjunct_instr + n
    | Instr ->
        c.n_instr <- c.n_instr + n
    | CalleePrePost ->
        c.n_callee_pre_post <- c.n_callee_pre_post + n
    | BoMemLocs ->
        c.n_bo_mem_locs <- c.n_bo_mem_locs + n
    | BoCalleeLocs ->
        c.n_bo_callee_locs <- c.n_bo_callee_locs + n )


let count_step kind = count_steps kind 1

let pause_counters (c : counters) =
  if sample_resources then (
    c.cpu_before <- c.cpu_before +. (cpu_now () -. c.cpu_start) ;
    c.words_before <- c.words_before +. (words_now () -. c.words_start) )


let restart_counters (c : counters) =
  if sample_resources then (
    c.cpu_start <- cpu_now () ;
    c.words_start <- words_now () )


let start_counters () =
  let c =
    { n_disjunct_instr= 0
    ; n_instr= 0
    ; n_callee_pre_post= 0
    ; n_bo_mem_locs= 0
    ; n_bo_callee_locs= 0
    ; cpu_before= 0.
    ; cpu_start= 0.
    ; words_before= 0.
    ; words_start= 0. }
  in
  restart_counters c ;
  DLS.set counters (Some c)


type state = Mtime.span option * counters option

let timer = DLS.new_key (fun () -> None)

let now () = Mtime_clock.now ()

let start () =
  DLS.set timer (Some {last_start_time= now (); previous_time_spent= Mtime.Span.zero}) ;
  start_counters ()


let time_since {last_start_time; previous_time_spent} =
  Mtime.Span.add previous_time_spent (Mtime.span (now ()) last_start_time)


let suspend () : state =
  let current_timer = DLS.get timer in
  DLS.set timer None ;
  let current_counters = DLS.get counters in
  DLS.set counters None ;
  Option.iter current_counters ~f:pause_counters ;
  (Option.map current_timer ~f:time_since, current_counters)


let resume ((t, c) : state) =
  Option.map t ~f:(fun previous_time_spent -> {last_start_time= now (); previous_time_spent})
  |> DLS.set timer ;
  Option.iter c ~f:restart_counters ;
  DLS.set counters c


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
  let check_timeout timeout =
    let span = get () in
    if Float.(span >. timeout) then (
      Stats.incr_timeouts () ;
      raise (Timeout span) )
  in
  Option.iter ~f:check_total_timeout Config.timeout_total ;
  Option.iter ~f:check_timeout Config.timeout


let with_total_budget ~on_timeout ~f =
  if Option.is_none Config.timeout_total then f ()
  else
    let previous = DLS.get total_start in
    DLS.set total_start (Some (now ())) ;
    Exn.protect
      ~f:(fun () -> try f () with TotalTimeout span -> on_timeout span)
      ~finally:(fun () -> DLS.set total_start previous)


let steps_of (c : counters) ~wall_s ~outcome =
  pause_counters c ;
  { disjunct_instr= c.n_disjunct_instr
  ; instr= c.n_instr
  ; callee_pre_post= c.n_callee_pre_post
  ; bo_mem_locs= c.n_bo_mem_locs
  ; bo_callee_locs= c.n_bo_callee_locs
  ; wall_s
  ; cpu_s= c.cpu_before
  ; minor_words= c.words_before
  ; outcome }


let time ?on_steps timeable ~on_timeout ~f =
  let timer = suspend () in
  start () ;
  let outcome = ref "exception" in
  let result =
    Exn.protect
      ~f:(fun () ->
        let result =
          try f () with
          | Timeout span ->
              outcome := "timeout" ;
              on_timeout span
          | exn ->
              IExn.reraise_after exn ~f:(fun () ->
                  outcome := "exception:" ^ Stdlib.Printexc.exn_slot_name exn )
        in
        if String.equal !outcome "exception" then outcome := "ok" ;
        result )
      ~finally:(fun () ->
        let wall_s = get () in
        Stats.add_timing timeable wall_s ;
        ( match (on_steps, DLS.get counters) with
        | Some on_steps, Some c ->
            on_steps (steps_of c ~wall_s ~outcome:!outcome)
        | _ ->
            () ) ;
        resume timer )
  in
  result

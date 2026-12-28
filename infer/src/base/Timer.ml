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

type state = Mtime.span option

let timer = DLS.new_key (fun () -> None)

let now () = Mtime_clock.now ()

let start () = DLS.set timer (Some {last_start_time= now (); previous_time_spent= Mtime.Span.zero})

let time_since {last_start_time; previous_time_spent} =
  Mtime.Span.add previous_time_spent (Mtime.span (now ()) last_start_time)


let suspend () : state =
  let current_timer = DLS.get timer in
  DLS.set timer None ;
  Option.map current_timer ~f:time_since


let resume (t : state) =
  Option.map t ~f:(fun previous_time_spent -> {last_start_time= now (); previous_time_spent})
  |> DLS.set timer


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


(** whether a computation under {!time} or {!with_total_budget} timed out since the last
    {!reclaim_after_timeout} *)
let timed_out = DLS.new_key (fun () -> false)

let reclaim_pending () = DLS.get timed_out

let with_total_budget ~on_timeout ~f =
  if Option.is_none Config.timeout_total then f ()
  else
    let previous = DLS.get total_start in
    DLS.set total_start (Some (now ())) ;
    Exn.protect
      ~f:(fun () ->
        try f ()
        with TotalTimeout span ->
          DLS.set timed_out true ;
          on_timeout span )
      ~finally:(fun () -> DLS.set total_start previous)


let time timeable ~on_timeout ~f =
  let timer = suspend () in
  start () ;
  let result =
    Exn.protect
      ~f:(fun () ->
        try f ()
        with Timeout span ->
          DLS.set timed_out true ;
          on_timeout span )
      ~finally:(fun () ->
        Stats.add_timing timeable (get ()) ;
        resume timer )
  in
  result


let reclaim_after_timeout () =
  if DLS.get timed_out then (
    DLS.set timed_out false ;
    (* Whatever the timed-out computations built is garbage now. The incremental major GC would
       only free it as the next tasks allocate, so their memory would add up with it. Under
       multicore a full major collection stops every domain, so the incremental GC keeps it there. *)
    if not Config.multicore then Gc.full_major () )
